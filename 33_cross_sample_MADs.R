# Combine the results of the portfolio sorts


# Packages and Options ----------------------------------------------------
library(tidyverse)
library(RSQLite)
library(dbplyr)
library(RPostgres)
library(arrow)


# Databases ---------------------------------------------------------------
# Comparison database for results
data_crsp_changes <- dbConnect(SQLite(), 
                               "Data/data_crsp_changes.sqlite", 
                               extended_types = TRUE)

# Low correlation paths 
least_correlated_paths_siz <- dbReadTable(data_crsp_changes, "least_correlated_paths_siz")

# Grids
setup_grid <- read_feather("Data/cluster_grid.feather")
setup_grid_small <- read_feather("Data/cluster_grid_small.feather")

# Grid with the least correlated paths 
setup_grid_least_corr <- setup_grid |>
  left_join(least_correlated_paths_siz |> select(ID) |> mutate(ind_least_corr = 1, ID = as.integer(ID)), by = c("ID")) |>
  mutate(ind_least_corr = ifelse(is.na(ind_least_corr), 0, ind_least_corr)) |>
  subset(ind_least_corr == 1) |>
  select(-ind_least_corr)

# Remove IDs --------------------------------------------------------------
filter_variables <- c("sv_rmom", "sv_rev", "sv_csi", "sv_cfv", 
                      "sv_eprd", "sv_beta", "sv_bfp")

# Check IDs that conform
IDs_to_use <- setup_grid |> 
  filter(!(sorting_variable %in% filter_variables & drop_stock_age_at == 2)) |> 
  pull(ID)

IDs_to_use_least_corr  <- setup_grid_least_corr  |> 
  filter(!(sorting_variable %in% filter_variables & drop_stock_age_at == 2)) |> 
  pull(ID)



# SIZ_SIZ vs CIZ_CIZ ------------------------------------------------------
for(sorting_variable in unique(setup_grid$sorting_variable)) {
  cat(sorting_variable, "\n")
  
  timeseries_CIZ_CIZ <- open_dataset(paste0("Data/full_timeseries_CIZ_CIZ/sorting_variable=", 
                                            sorting_variable)) |> 
    select(ID, month, premium_CIZ_CIZ = premium) |> 
    filter(ID %in% IDs_to_use) |> 
    collect()
  
  timeseries_SIZ_SIZ <- open_dataset(paste0("Data/full_timeseries_SIZ_SIZ/sorting_variable=", 
                                            sorting_variable)) |> 
    select(ID, month, premium_SIZ_SIZ = premium) |> 
    filter(ID %in% IDs_to_use) |> 
    collect()
  
  timeseries_merged <- timeseries_CIZ_CIZ |> 
    full_join(timeseries_SIZ_SIZ,
              join_by(ID == ID,
                      month == month)) |> 
    mutate(absolute_difference = abs(premium_CIZ_CIZ - premium_SIZ_SIZ) * 100) |>  # as premium is in decimal
    select(-starts_with("premium_"))
  
  # Time series
  mad_timeseries <- timeseries_merged |> 
    group_by(month) |> 
    summarize(sorting_variable = sorting_variable,
              mad = mean(absolute_difference, na.rm = TRUE),
              mad_conditional = mean(absolute_difference[absolute_difference > 0.01], na.rm = TRUE),
              mad_001bp = sum(absolute_difference > 0.0001, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              mad_1bp = sum(absolute_difference > 0.01, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              mad_10bp = sum(absolute_difference > 0.1, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              mad_100bp = sum(absolute_difference > 1, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              missing_matches = sum(is.na(absolute_difference)),
              .groups = "drop")
  
  ## Save
  mad_timeseries |>   
    dbWriteTable(
      conn = data_crsp_changes,
      name = "mad_full_timeseries",
      value = _,
      overwrite = ifelse(sorting_variable == unique(setup_grid$sorting_variable)[1], TRUE, FALSE),
      append = ifelse(sorting_variable != unique(setup_grid$sorting_variable)[1], TRUE, FALSE)
    )
  
  # Cross section (= ID)
  mad_crosssection <- timeseries_merged |> 
    group_by(ID) |> 
    summarize(sorting_variable = sorting_variable,
              mad = mean(absolute_difference, na.rm = TRUE),
              mad_conditional = mean(absolute_difference[absolute_difference > 0.01], na.rm = TRUE),
              mad_001bp = sum(absolute_difference > 0.0001, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              mad_1bp = sum(absolute_difference > 0.01, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              mad_10bp = sum(absolute_difference > 0.1, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              mad_100bp = sum(absolute_difference > 1, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              missing_matches = sum(is.na(absolute_difference)),
              .groups = "drop")
  
  ## Save
  mad_crosssection |>   
    dbWriteTable(
      conn = data_crsp_changes,
      name = "mad_full_crosssection",
      value = _,
      overwrite = ifelse(sorting_variable == unique(setup_grid$sorting_variable)[1], TRUE, FALSE),
      append = ifelse(sorting_variable != unique(setup_grid$sorting_variable)[1], TRUE, FALSE)
    )
  
  rm(timeseries_merged, timeseries_CIZ_CIZ, timeseries_SIZ_SIZ, 
     mad_timeseries, mad_crosssection)
}

# CIZ_CIZ vs CIZ_payret ------------------------------------------------------
for(sorting_variable in unique(setup_grid$sorting_variable)) {
  cat(sorting_variable, "\n")
  
  timeseries_CIZ_CIZ <- open_dataset(paste0("Data/full_timeseries_CIZ_CIZ/sorting_variable=", 
                                            sorting_variable)) |> 
    select(ID, month, premium_CIZ_CIZ = premium) |> 
    filter(ID %in% IDs_to_use) |> 
    collect()
  
  timeseries_CIZ_payret <- open_dataset(paste0("Data/full_timeseries_CIZ_payret/sorting_variable=", 
                                            sorting_variable)) |> 
    select(ID, month, premium_CIZ_payret = premium) |> 
    filter(ID %in% IDs_to_use) |> 
    collect() |>
    mutate(month = as.Date(month))
  
  timeseries_merged_modified <- timeseries_CIZ_CIZ |> 
    left_join(timeseries_CIZ_payret,
              join_by(ID == ID,
                      month == month)) |> 
    mutate(absolute_difference = abs(premium_CIZ_CIZ - premium_CIZ_payret) * 100) |>  # as premium is in decimal
    select(-starts_with("premium_"))
  
  # Time series
  mad_timeseries_modified <- timeseries_merged_modified |> 
    group_by(month) |> 
    summarize(sorting_variable = sorting_variable,
              mad = mean(absolute_difference, na.rm = TRUE),
              mad_conditional = mean(absolute_difference[absolute_difference > 0.01], na.rm = TRUE),
              mad_001bp = sum(absolute_difference > 0.0001, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              mad_1bp = sum(absolute_difference > 0.01, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              mad_10bp = sum(absolute_difference > 0.1, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              mad_100bp = sum(absolute_difference > 1, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              missing_matches = sum(is.na(absolute_difference)),
              .groups = "drop")
  
  ## Save
  mad_timeseries_modified |>   
    dbWriteTable(
      conn = data_crsp_changes,
      name = "mad_full_timeseries_modified",
      value = _,
      overwrite = ifelse(sorting_variable == unique(setup_grid$sorting_variable)[1], TRUE, FALSE),
      append = ifelse(sorting_variable != unique(setup_grid$sorting_variable)[1], TRUE, FALSE)
    )
  
  # Cross section (= ID)
  mad_crosssection_modified <- timeseries_merged_modified |> 
    group_by(ID) |> 
    summarize(sorting_variable = sorting_variable,
              mad = mean(absolute_difference, na.rm = TRUE),
              mad_conditional = mean(absolute_difference[absolute_difference > 0.01], na.rm = TRUE),
              mad_001bp = sum(absolute_difference > 0.0001, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              mad_1bp = sum(absolute_difference > 0.01, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              mad_10bp = sum(absolute_difference > 0.1, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              mad_100bp = sum(absolute_difference > 1, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              missing_matches = sum(is.na(absolute_difference)),
              .groups = "drop")
  
  ## Save
  mad_crosssection_modified |>   
    dbWriteTable(
      conn = data_crsp_changes,
      name = "mad_full_crosssection_modified",
      value = _,
      overwrite = ifelse(sorting_variable == unique(setup_grid$sorting_variable)[1], TRUE, FALSE),
      append = ifelse(sorting_variable != unique(setup_grid$sorting_variable)[1], TRUE, FALSE)
    )
  
  rm(timeseries_merged_modified, timeseries_CIZ_CIZ, timeseries_CIZ_payret, 
     mad_timeseries_modified, mad_crosssection_modified)
}


# SIZ_SIZ vs CIZ_CIZ - least correlated paths ----------------------------------
for(sorting_variable in unique(setup_grid_least_corr$sorting_variable)) {
  cat(sorting_variable, "\n")
  
  timeseries_CIZ_CIZ <- open_dataset(paste0("Data/full_timeseries_CIZ_CIZ/sorting_variable=", 
                                            sorting_variable)) |> 
    select(ID, month, premium_CIZ_CIZ = premium) |> 
    filter(ID %in% IDs_to_use_least_corr) |> 
    collect()
  
  timeseries_SIZ_SIZ <- open_dataset(paste0("Data/full_timeseries_SIZ_SIZ/sorting_variable=", 
                                            sorting_variable)) |> 
    select(ID, month, premium_SIZ_SIZ = premium) |> 
    filter(ID %in% IDs_to_use_least_corr) |> 
    collect()
  
  timeseries_merged <- timeseries_CIZ_CIZ |> 
    full_join(timeseries_SIZ_SIZ,
              join_by(ID == ID,
                      month == month)) |> 
    mutate(absolute_difference = abs(premium_CIZ_CIZ - premium_SIZ_SIZ) * 100) |>  # as premium is in decimal
    select(-starts_with("premium_"))
  
  # Time series
  mad_timeseries <- timeseries_merged |> 
    group_by(month) |> 
    mutate(number = 1, 
           obs_month = sum(number)) |>
    subset(obs_month > 1) |>
    select(-number, -obs_month) |>
    summarize(sorting_variable = sorting_variable,
              mad = mean(absolute_difference, na.rm = TRUE),
              mad_conditional = mean(absolute_difference[absolute_difference > 0.01], na.rm = TRUE),
              mad_001bp = sum(absolute_difference > 0.0001, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              mad_1bp = sum(absolute_difference > 0.01, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              mad_10bp = sum(absolute_difference > 0.1, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              mad_100bp = sum(absolute_difference > 1, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              missing_matches = sum(is.na(absolute_difference)),
              .groups = "drop")
  
  ## Save
  mad_timeseries |>   
    dbWriteTable(
      conn = data_crsp_changes,
      name = "mad_full_timeseries_least_corr",
      value = _,
      overwrite = ifelse(sorting_variable == unique(setup_grid_least_corr$sorting_variable)[1], TRUE, FALSE),
      append = ifelse(sorting_variable != unique(setup_grid_least_corr$sorting_variable)[1], TRUE, FALSE)
    )
  
  # Cross section (= ID)
  mad_crosssection <- timeseries_merged |> 
    group_by(ID) |> 
    summarize(sorting_variable = sorting_variable,
              mad = mean(absolute_difference, na.rm = TRUE),
              mad_conditional = mean(absolute_difference[absolute_difference > 0.01], na.rm = TRUE),
              mad_001bp = sum(absolute_difference > 0.0001, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              mad_1bp = sum(absolute_difference > 0.01, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              mad_10bp = sum(absolute_difference > 0.1, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              mad_100bp = sum(absolute_difference > 1, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              missing_matches = sum(is.na(absolute_difference)),
              .groups = "drop")
  
  ## Save
  mad_crosssection |>   
    dbWriteTable(
      conn = data_crsp_changes,
      name = "mad_full_crosssection_least_corr",
      value = _,
      overwrite = ifelse(sorting_variable == unique(setup_grid_least_corr$sorting_variable)[1], TRUE, FALSE),
      append = ifelse(sorting_variable != unique(setup_grid_least_corr$sorting_variable)[1], TRUE, FALSE)
    )
  
  rm(timeseries_merged, timeseries_CIZ_CIZ, timeseries_SIZ_SIZ, 
     mad_timeseries, mad_crosssection)
}


# SIZ_SIZ vs CIZ_new (only reinvestment return differences) ------------------------------------------------------
for(sorting_variable in unique(setup_grid$sorting_variable)) {
  cat(sorting_variable, "\n")
  
  timeseries_CIZ_new_m <- open_dataset(paste0("Data/full_timeseries_CIZ_new_m/sorting_variable=", 
                                            sorting_variable)) |> 
    select(ID, month, premium_CIZ_new_m = premium) |> 
    filter(ID %in% IDs_to_use) |> 
    collect()
  
  timeseries_SIZ_SIZ <- open_dataset(paste0("Data/full_timeseries_SIZ_SIZ/sorting_variable=", 
                                            sorting_variable)) |> 
    select(ID, month, premium_SIZ_SIZ = premium) |> 
    filter(ID %in% IDs_to_use) |> 
    collect()
  
  timeseries_merged <- timeseries_CIZ_new_m  |> 
    full_join(timeseries_SIZ_SIZ,
              join_by(ID == ID,
                      month == month)) |> 
    mutate(absolute_difference = abs(premium_CIZ_new_m - premium_SIZ_SIZ) * 100) |>  # as premium is in decimal
    select(-starts_with("premium_"))
  
  # Time series
  mad_timeseries <- timeseries_merged |> 
    group_by(month) |> 
    summarize(sorting_variable = sorting_variable,
              mad = mean(absolute_difference, na.rm = TRUE),
              mad_conditional = mean(absolute_difference[absolute_difference > 0.01], na.rm = TRUE),
              mad_001bp = sum(absolute_difference > 0.0001, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              mad_1bp = sum(absolute_difference > 0.01, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              mad_10bp = sum(absolute_difference > 0.1, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              mad_100bp = sum(absolute_difference > 1, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              missing_matches = sum(is.na(absolute_difference)),
              .groups = "drop")
  
  ## Save
  mad_timeseries |>   
    dbWriteTable(
      conn = data_crsp_changes,
      name = "mad_full_timeseries_new_m",
      value = _,
      overwrite = ifelse(sorting_variable == unique(setup_grid$sorting_variable)[1], TRUE, FALSE),
      append = ifelse(sorting_variable != unique(setup_grid$sorting_variable)[1], TRUE, FALSE)
    )
  
  # Cross section (= ID)
  mad_crosssection <- timeseries_merged |> 
    group_by(ID) |> 
    summarize(sorting_variable = sorting_variable,
              mad = mean(absolute_difference, na.rm = TRUE),
              mad_conditional = mean(absolute_difference[absolute_difference > 0.01], na.rm = TRUE),
              mad_001bp = sum(absolute_difference > 0.0001, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              mad_1bp = sum(absolute_difference > 0.01, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              mad_10bp = sum(absolute_difference > 0.1, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              mad_100bp = sum(absolute_difference > 1, na.rm = TRUE)/sum(absolute_difference > 0, na.rm = TRUE)*100,
              missing_matches = sum(is.na(absolute_difference)),
              .groups = "drop")
  
  ## Save
  mad_crosssection |>   
    dbWriteTable(
      conn = data_crsp_changes,
      name = "mad_full_crosssection_new_m",
      value = _,
      overwrite = ifelse(sorting_variable == unique(setup_grid$sorting_variable)[1], TRUE, FALSE),
      append = ifelse(sorting_variable != unique(setup_grid$sorting_variable)[1], TRUE, FALSE)
    )
  
  rm(timeseries_merged, timeseries_CIZ_new_m, timeseries_SIZ_SIZ, 
     mad_timeseries, mad_crosssection)
}





# Following code is no longer needed

# SIZ_SIZ vs SIZ_CIZ ------------------------------------------------------
for(sorting_variable in unique(setup_grid_small$sorting_variable)) {
  cat(sorting_variable, "\n")
  
  timeseries_SIZ_CIZ <- open_dataset(paste0("Data/full_timeseries_SIZ_CIZ/sorting_variable=", 
                                            sorting_variable)) |> 
    select(ID, month, premium_SIZ_CIZ = premium) |> 
    filter(ID %in% IDs_to_use) |> 
    collect()
  
  timeseries_SIZ_SIZ <- open_dataset(paste0("Data/full_timeseries_SIZ_SIZ/sorting_variable=", 
                                            sorting_variable)) |> 
    select(ID, month, premium_SIZ_SIZ = premium) |> 
    filter(ID %in% IDs_to_use) |> 
    collect()
  
  timeseries_merged <- timeseries_SIZ_CIZ |> 
    full_join(timeseries_SIZ_SIZ,
              join_by(ID == ID,
                      month == month)) |> 
    mutate(absolute_difference = abs(premium_SIZ_CIZ - premium_SIZ_SIZ) * 100) |>  # as premium is in decimal
    select(-starts_with("premium_"))
  
  # Time series
  mad_timeseries <- timeseries_merged |> 
    group_by(month) |> 
    summarize(sorting_variable = sorting_variable,
              mad = mean(absolute_difference, na.rm = TRUE),
              missing_matches = sum(is.na(absolute_difference)),
              .groups = "drop")
  
  ## Save
  mad_timeseries |>   
    dbWriteTable(
      conn = data_crsp_changes,
      name = "mad_ret_only_timeseries",
      value = _,
      overwrite = ifelse(sorting_variable == unique(setup_grid_small$sorting_variable)[1], TRUE, FALSE),
      append = ifelse(sorting_variable != unique(setup_grid_small$sorting_variable)[1], TRUE, FALSE)
    )
  
  # Cross section (= ID)
  mad_crosssection <- timeseries_merged |> 
    group_by(ID) |> 
    summarize(sorting_variable = sorting_variable,
              mad = mean(absolute_difference, na.rm = TRUE),
              missing_matches = sum(is.na(absolute_difference)),
              .groups = "drop")
  
  ## Save
  mad_crosssection |>   
    dbWriteTable(
      conn = data_crsp_changes,
      name = "mad_ret_only_crosssection",
      value = _,
      overwrite = ifelse(sorting_variable == unique(setup_grid_small$sorting_variable)[1], TRUE, FALSE),
      append = ifelse(sorting_variable != unique(setup_grid_small$sorting_variable)[1], TRUE, FALSE)
    )
  
  rm(timeseries_merged, timeseries_SIZ_CIZ, timeseries_SIZ_SIZ, 
     mad_timeseries, mad_crosssection)
}

# SIZ_SIZ vs CIZ_SIZ ------------------------------------------------------
for(sorting_variable in unique(setup_grid_small$sorting_variable)) {
  cat(sorting_variable, "\n")
  
  timeseries_CIZ_SIZ <- open_dataset(paste0("Data/full_timeseries_CIZ_SIZ/sorting_variable=", 
                                            sorting_variable)) |> 
    select(ID, month, premium_CIZ_SIZ = premium) |> 
    filter(ID %in% IDs_to_use) |> 
    collect()
  
  timeseries_SIZ_SIZ <- open_dataset(paste0("Data/full_timeseries_SIZ_SIZ/sorting_variable=", 
                                            sorting_variable)) |> 
    select(ID, month, premium_SIZ_SIZ = premium) |> 
    filter(ID %in% IDs_to_use) |> 
    collect()
  
  timeseries_merged <- timeseries_CIZ_SIZ |> 
    full_join(timeseries_SIZ_SIZ,
              join_by(ID == ID,
                      month == month)) |> 
    mutate(absolute_difference = abs(premium_CIZ_SIZ - premium_SIZ_SIZ) * 100) |>  # as premium is in decimal
    select(-starts_with("premium_"))
  
  # Time series
  mad_timeseries <- timeseries_merged |> 
    group_by(month) |> 
    summarize(sorting_variable = sorting_variable,
              mad = mean(absolute_difference, na.rm = TRUE),
              missing_matches = sum(is.na(absolute_difference)),
              .groups = "drop")
  
  ## Save
  mad_timeseries |>   
    dbWriteTable(
      conn = data_crsp_changes,
      name = "mad_sv_only_timeseries",
      value = _,
      overwrite = ifelse(sorting_variable == unique(setup_grid_small$sorting_variable)[1], TRUE, FALSE),
      append = ifelse(sorting_variable != unique(setup_grid_small$sorting_variable)[1], TRUE, FALSE)
    )
  
  # Cross section (= ID)
  mad_crosssection <- timeseries_merged |> 
    group_by(ID) |> 
    summarize(sorting_variable = sorting_variable,
              mad = mean(absolute_difference, na.rm = TRUE),
              missing_matches = sum(is.na(absolute_difference)),
              .groups = "drop")
  
  ## Save
  mad_crosssection |>   
    dbWriteTable(
      conn = data_crsp_changes,
      name = "mad_sv_only_crosssection",
      value = _,
      overwrite = ifelse(sorting_variable == unique(setup_grid_small$sorting_variable)[1], TRUE, FALSE),
      append = ifelse(sorting_variable != unique(setup_grid_small$sorting_variable)[1], TRUE, FALSE)
    )
  
  rm(timeseries_merged, timeseries_CIZ_SIZ, timeseries_SIZ_SIZ, 
     mad_timeseries, mad_crosssection)
}

# Disconnect -----------------------------------------------------
dbDisconnect(data_crsp_changes)
