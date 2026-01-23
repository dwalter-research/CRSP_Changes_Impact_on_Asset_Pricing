# Compute portfolio sorts
## This file is meant to be used on a cluster to run in parallel


# Setup ------------------------------------------------------------
sets <- 68 # number of sorting variables
data_versions <- c("CIZ_CIZ", "SIZ_SIZ")

# Get Cluster Job ID
cluster_id <- as.integer(Sys.getenv("SGE_TASK_ID"))

# Existing files
files_ran <- list.files("Project_CRSP_changes/Results_alt_CAPM/")
files_ran <- substr(files_ran, 5, nchar(files_ran)-4)
  
# Packages 
library(tidyverse, lib.loc = '/gpfs/home/home/pweiss/R/x86_64-pc-linux-gnu-library/4.1')
library(sandwich, lib.loc = '/gpfs/home/home/pweiss/R/x86_64-pc-linux-gnu-library/4.1')
library(lmtest, lib.loc = '/gpfs/home/home/pweiss/R/x86_64-pc-linux-gnu-library/4.1')
library(arrow, lib.loc = '/gpfs/home/home/pweiss/R/x86_64-pc-linux-gnu-library/4.1')

set.seed("20211021")


# Functions --------------------------------------------------------
# Return evaluation function #################################
evaluate_CAPM_performance <- function(premium_data, factors_data) {
  data <- premium_data |> 
    inner_join(factors_data, by = "month") |> 
    drop_na()

  # CAPM
  capm <- coeftest(lm(premium ~ 1 + mkt_excess_alt, data = data), vcov = NeweyWest)
  
  # Output
  return(
    tibble(
      alpha_CAPM_alt = as.numeric(capm[1, 1]),
      t_CAPM_alt = as.numeric(capm[1,3])
    )
  )
}


# Mapping ----------------------------------------------------------
setup_grid <- read_feather("Project_CRSP_changes/Data/cluster_grid.feather") 
the_sorting_variable <- unique(setup_grid$sorting_variable)[cluster_id]

# Short feedback
cat(paste("Starting Esimation", the_sorting_variable, " - ", Sys.time()), "\n")

# Data 
factors_monthly <- read_feather("Project_CRSP_changes/Data/cluster_mkt_excess_alt.feather")

# Execute across data versions
for(data_version in data_versions) {
  cat(paste("  Data Version:", data_version, "\n"))
  
  if(grepl(pattern = "SIZ", x = data_version)) {
    factors_monthly_specific <- factors_monthly |> 
      select(month, mkt_excess_alt = mkt_excess_alt_SIZ)
  } else {
    factors_monthly_specific <- factors_monthly |> 
      select(month, mkt_excess_alt = mkt_excess_alt_CIZ)
  }

  # Data
  premia <- open_dataset(paste0(
    "Project_CRSP_changes/full_timeseries_",
    data_version,
    "/sorting_variable=", 
    the_sorting_variable
  )) |>
    select(ID, month, premium) |> 
    collect()

  # Compute
  data_results <- premia |> 
    group_by(ID) |> 
    summarize(performance = evaluate_CAPM_performance(
      premium_data = pick(everything()),
      factors_data = factors_monthly_specific
    ),
      .groups = "drop"
    ) |>
    unnest(performance)

  # Save
  data_results |> write_feather(sink = 
    paste0(
      "Project_CRSP_changes/Results_alt_CAPM/result_", 
      data_version, 
      "_", 
      the_sorting_variable, 
    ".feather"
    )
  )

  cat(paste("  Estimation Done", data_version, " - ", Sys.time()), "\n")
}