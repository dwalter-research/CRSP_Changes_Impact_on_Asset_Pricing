# Aggregate all time series


# Setup ------------------------------------------------------------
# Packages 
library(tidyverse, lib.loc = '/gpfs/home/home/pweiss/R/x86_64-pc-linux-gnu-library/4.1')
library(arrow, lib.loc = '/gpfs/home/home/pweiss/R/x86_64-pc-linux-gnu-library/4.1')


# Result aggregation -----------------------------------------------
if(Sys.getenv("SGE_TASK_ID") == 1) {
  # Starting
  cat(paste("Starting Result Aggregation - ", Sys.time()), "\n")
  
  data_files <- list.files(paste0("Project_CRSP_changes/Results_", data_version))
  data_files <- paste0("Project_CRSP_changes/Results_", data_version, "/", data_files, sep = "")
  
  data_grid_results <- data_files |> 
    map(read_feather) |> 
    list_rbind()
  
  write_feather(data_grid_results,
                paste0("Project_CRSP_changes/Data/data_grid_results_", data_version, ".feather"))
  
  rm(data_grid_results, data_files)
}


# Aggregate timeseries ---------------------------------------------
# Sorting data
if(data_version %in% c("SIZ_CIZ", "CIZ_SIZ")) {
  setup_grid <- read_feather("Project_CRSP_changes/Data/cluster_grid_small.feather") 
} else {
  setup_grid <- read_feather("Project_CRSP_changes/Data/cluster_grid.feather") 
}

# Get job id
sv_number <- as.integer(Sys.getenv("SGE_TASK_ID"))

# Variable
the_variable <- unique(setup_grid$sorting_variable)[sv_number]

# IDS
sv_ids <- setup_grid |> 
  filter(sorting_variable == the_variable) |> 
  pull(ID)

# Starting
cat(paste("Starting TS Aggregation - ", the_variable, " - ", Sys.time()), "\n")

# File names
sv_filenames <- paste0("Project_CRSP_changes/Timeseries_", data_version, "/set_", sv_ids, ".feather" , sep = "")

# Combine all data
data_timeseries <- sv_filenames |> 
  map(read_feather)

## Rename
names(data_timeseries) <- sv_ids

## Paste to tidy format
data_timeseries <- data_timeseries |> 
  list_rbind(names_to = "ID")

# Path
parquet_path <- paste0("Project_CRSP_changes/full_timeseries_", data_version, "/sorting_variable=", the_variable)

# Export to database
data_timeseries |> 
  write_dataset(path = parquet_path)
