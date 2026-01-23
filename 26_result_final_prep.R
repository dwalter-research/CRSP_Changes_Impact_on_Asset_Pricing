# Final result prep
## Collect results, cleaning, merge variables, and scale variables


# Packages ---------------------------------------------------------
library(tidyverse)
library(RSQLite)
library(arrow)


# General data ------------------------------------------------------------
# Access regular database
data_crsp_changes <- dbConnect(SQLite(), 
                               "Data/data_crsp_changes.sqlite", 
                               extended_types = TRUE)

# SV Groups 
sv_groups <- dbReadTable(data_crsp_changes, "sv_groups")

# Node Text 
mapping_nodes <- dbReadTable(data_crsp_changes, "mapping_nodes")


# Loop through data versions ----------------------------------------------
for(data_version in c("SIZ_SIZ", "CIZ_payret","CIZ_CIZ", "CIZ_new_m")) {
  
  # Data files -------------------------------------------------------
  # Data premium results 
  data_result <- read_feather(paste0("Data/data_grid_results_", data_version, ".feather"))
  
  
  # Cleaning ---------------------------------------------------------
  # Some variables require a history of stock returns, which mutes the drop_stock_age filter
  filter_variables <- c("sv_rmom", "sv_rev", "sv_csi", "sv_cfv", 
                        "sv_eprd", "sv_beta", "sv_bfp")
  
  # Premiums results
  data_result <- data_result |> 
    filter(!(sorting_variable %in% filter_variables & drop_stock_age_at == 2))            
  
  
  # Merging ----------------------------------------------------------
  # Premiums results
  data_result <- data_result |> 
    left_join(sv_groups, by = join_by("sorting_variable" == "sv"))
  
  
  # Rescaling --------------------------------------------------------
  # Premiums results
  ## Rescale
  data_result <- data_result |> 
    mutate(mean = mean * 100,
           across(starts_with("se"), ~ .x * 100),
           across(starts_with("alpha"), ~ .x * 100))
  
  ## Reorder
  data_result <- data_result |> 
    arrange(group, sorting_variable) |> 
    mutate(SV = str_to_upper(substr(sorting_variable, 4, nchar(sorting_variable))),
           SV = str_replace(SV, "_", ""),
           SV_order = as.numeric(factor(SV, levels = unique(SV), ordered = TRUE)))
  
  ## Rename nodes
  data_result <- data_result |> 
    mutate(value_weighted = case_when(value_weighted == FALSE ~ "EW",
                                      value_weighted == TRUE ~ "VW"),
           sorting_method = case_when(sorting_method == "single" ~ "Single",
                                      sorting_method == "dbl_ind" ~ "Independent",
                                      sorting_method == "dbl_dep" ~ "Dependent"),
           include_financials = case_when(include_financials == TRUE ~ "Included",
                                          include_financials == FALSE ~ "Excluded"),
           include_utilities = case_when(include_utilities == TRUE ~ "Included",
                                         include_utilities == FALSE ~ "Excluded"),
           drop_earnings = case_when(drop_earnings == TRUE ~ "Yes",
                                     drop_earnings == FALSE ~ "No"),
           drop_bookequity = case_when(drop_bookequity == TRUE ~ "Yes",
                                       drop_bookequity == FALSE ~ "No"),
           exchanges = case_when(exchanges == "NYSE" ~ "NYSE",
                                 exchanges == "NYSE|NASDAQ|AMEX" ~ "All"))
  
  
  # Save results -----------------------------------------------------
  # Premium results
  data_result |> 
    dbWriteTable(conn = data_crsp_changes,
                 name = paste0("data_premium_results_", data_version), 
                 value = _, 
                 overwrite = TRUE)
  
  # Delete
  rm(data_result)
}

# Disconnect
dbDisconnect(data_crsp_changes)
