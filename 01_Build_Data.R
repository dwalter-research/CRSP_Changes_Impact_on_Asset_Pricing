# This script builds all data

# House keeping function -------------------------------------------
# Echo?
option_echo <- TRUE

# Implement source for file
run_source <- function(file_name) {
  # Print time
  print(as.character(Sys.time()))
  
  # Source file
  source(file_name, echo = option_echo)
  
  # Clean afterwards (not perfect in any way, restart strictly better)
  rm(list = ls()[which(!(ls() %in% c("run_source", "option_echo", 
                                     "start_date", "end_date", 
                                     "data_version")))])
  invisible(lapply(paste('package:',names(sessionInfo()$otherPkgs),sep=""),
                   detach,
                   character.only=TRUE,
                   unload=TRUE))
}


# Options -----------------------------------------------------------------
# Dates
start_date <- as.Date("1968-01-01")
end_date <- as.Date("2023-12-31")


# Remove legacy files ----------------------------------------------
file.remove("Data/data_crsp_changes_SIZ.sqlite")
file.remove("Data/data_crsp_changes_CIZ.sqlite")
file.remove("Data/data_crsp_changes_CIZ_payret.sqlite")
file.remove("Data/data_factors.Rdata")
file.remove("Data/data_grid.RData")
file.remove("Data/data_sorts_SIZ.RData")
file.remove("Data/data_sorts_CIZ.RData")
file.remove("Data/data_sorts_CIZ_payret.RData")
file.remove("Data/data_grid_results_SIZ.sqlite")
file.remove("Data/data_grid_results_CIZ.sqlite")
file.remove("Data/data_grid_results_CIZ_payret.sqlite")


# Source files -----------------------------------------------------
set.seed("20211021")
run_source("10_1_data_SIZ.R")
run_source("10_2_data_CIZ.R")
run_source("10_3_data_CIZ_payret.R")

# SIZ sorting variables
data_version <- "SIZ" 
set.seed("20211021")
run_source("11_Sorting_variables_daily.R")
run_source("12_Sorting_variables_monthly.R")
run_source("13_Sorting_variables_quarterly.R")
run_source("14_Sorting_variables_yearly.R")

# CIZ sorting variables
data_version <- "CIZ" 
set.seed("20211021")
run_source("11_Sorting_variables_daily.R")
run_source("12_Sorting_variables_monthly.R")
run_source("13_Sorting_variables_quarterly.R")
run_source("14_Sorting_variables_yearly.R")

# Payday_ret sorting variables
data_version <- "CIZ_payret" 
set.seed("20211021")
run_source("11_Sorting_variables_daily.R")
run_source("12_Sorting_variables_monthly.R")
run_source("13_Sorting_variables_quarterly.R")
run_source("14_Sorting_variables_yearly.R")

# Remaining overhead
run_source("15_Sorting_variable_groups.R")
run_source("16_Sorting_variables_direction.R")
run_source("17_Decision_Nodes.R")
run_source("18_Significance_in_original_paper.R")
run_source("19_Paths_original_paper.R")

# Prepare cluster
set.seed("20211021")
run_source("20_prep_cluster_general.R")

## ret: SIZ, sv: SIZ
set.seed("20211021")
return_database <- "Data/data_crsp_changes_SIZ.sqlite"
sv_database <- "Data/data_crsp_changes_SIZ.sqlite"
data_name <- "SIZ_SIZ"
run_source("21_prep_cluster_ret_sv_combination.R")

## ret: CIZ, sv: SIZ
set.seed("20211021")
return_database <- "Data/data_crsp_changes_CIZ.sqlite"
sv_database <- "Data/data_crsp_changes_SIZ.sqlite"
data_name <- "CIZ_SIZ"
run_source("21_prep_cluster_ret_sv_combination.R")

## ret: SIZ, sv: CIZ
set.seed("20211021")
return_database <- "Data/data_crsp_changes_SIZ.sqlite"
sv_database <- "Data/data_crsp_changes_CIZ.sqlite"
data_name <- "SIZ_CIZ"
run_source("21_prep_cluster_ret_sv_combination.R")

## ret: CIZ, sv: CIZ
set.seed("20211021")
return_database <- "Data/data_crsp_changes_CIZ.sqlite"
sv_database <- "Data/data_crsp_changes_CIZ.sqlite"
data_name <- "CIZ_CIZ"
run_source("21_prep_cluster_ret_sv_combination.R")

## ret: CIZ_payret, sv: CIZ_payret
set.seed("20211021")
return_database <- "Data/data_crsp_changes_CIZ_payret.sqlite"
sv_database <- "Data/data_crsp_changes_CIZ_payret.sqlite"
data_name <- "CIZ_payret"
run_source("21_prep_cluster_ret_sv_combination.R")



# Post cluster -----------------------------------------------------
if(!any(list.files("Data") == "data_grid_results.sqlite")) stop("Is the cluster done?")
set.seed("20211021")
run_source("24_result_final_prep.R")


# Comparison data ---------------------------------------------------------
set.seed("20211021")

# Start date
start_date <- as.Date("1926-01-01")
run_source("30_crsp_comparison_data.R")
run_source("31_crsp_comparison.R")
run_source("32_portfolio_sort_combination.R")
run_source("33_cross_sample_MADs.R")


