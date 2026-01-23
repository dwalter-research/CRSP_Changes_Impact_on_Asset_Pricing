# Estimate cross-sample significance of differences in returns between
# SIZ_SIZ and CIZ_CIZ portfolio constructions, clustering standard errors

## To be executed on cluster


# Pptions and Packages ----------------------------------------------------
# Get Cluster Job ID
cluster_id <- as.integer(Sys.getenv("SGE_TASK_ID"))
sets <- 1904 # months (700) x sorting variables (68) / months_per_set (25)
set.seed(211021)

# Options
results_path <- "Significance_tests"

# Existing files
files_ran <- list.files("Project_CRSP_changes/Significance_tests/")
files_ran <- substr(files_ran, 6, nchar(files_ran)-4)

if(as.character(cluster_id) %in% files_ran & cluster_id != sets) {
  # File already ran w/o problems
  cat(paste("ID", cluster_id, "not needed"))
  stop("Already completed")
}

# Packages
library(tidyverse, lib.loc = library_location)
library(arrow, lib.loc = library_location)
library(multiwayvcov, lib.loc = library_location)

# Months and SV
months_per_set <- 25
jobs_per_variable <- 700 / months_per_set
cluster_id_sv <- ((cluster_id - 1) %/% jobs_per_variable) + 1
month_chunk <- ((cluster_id - 1) %% jobs_per_variable) + 1
cluster_id_months <- seq(
  from = (month_chunk - 1) * months_per_set + 1,
  to = month_chunk * months_per_set
)
months_to_use <- seq.Date(ymd("1965-01-01"), by = "month", length.out = 700)[cluster_id_months]


# Data --------------------------------------------------------------------
# Grids
setup_grid <- read_feather("Project_CRSP_changes/Data/cluster_grid.feather")

sorting_variable <- unique(setup_grid$sorting_variable)[cluster_id_sv]

# Remove IDs
filter_variables <- c(
  "sv_rmom", "sv_rev", "sv_csi",
  "sv_cfv", "sv_eprd", "sv_beta", "sv_bfp"
)

# Check IDs that conform
setup_grid <- setup_grid |> 
  filter(sorting_variable == unique(setup_grid$sorting_variable)[cluster_id_sv]) |>
  filter(!(sorting_variable %in% filter_variables & drop_stock_age_at == 2)) |> 
  mutate(ID = as.character(ID))

# Check IDs that conform
IDs_to_use <- setup_grid |>
  pull(ID)

# Choices
methodological_forks <- names(
  setup_grid |> 
    select(-ID, -sorting_variable, -n_portfolios_secondary)
)



# Function ---------------------------------------------------------------
estimate_difference_significance <- function(data) {
  linear_model <- lm(raw_difference ~ 1, data = data)

  cluster_vars <- data |> 
    summarize(across(everything(), ~length(unique(.)))) |>
    pivot_longer(everything(),
                 names_to = "var",
                 values_to = "n_unique") |>
    filter(n_unique > 1) |>
    pull(var)

  cluster_data <- data |> select(all_of(cluster_vars))
  vcov_multiway <- cluster.vcov(linear_model, cluster = cluster_data)

  t_stat <- linear_model$coefficients[1] / sqrt(vcov_multiway[1, 1])
  p_value_df1 <- 2 * pt(-abs(t_stat), df = 1) 
  p_value_norm <- 2 * pnorm(-abs(t_stat))
  
  return(tibble(
    "mean_diff" = linear_model$coefficients[1],
    "raw_difference_pvalue_naive" = summary(linear_model)$coefficients[1,4],
    "raw_difference_pvalue_t_df1" = p_value_df1,
    "raw_difference_pvalue_norm" = p_value_norm
  ))
}

# SIZ_SIZ vs CIZ_CIZ ------------------------------------------------------
sv_specific_grid <- setup_grid |> 
  filter(sorting_variable == !!sorting_variable) |> 
  mutate(across(-ID, as.factor))

timeseries_CIZ_CIZ <- open_dataset(paste0("Project_CRSP_changes/Data/full_timeseries_CIZ_CIZ/sorting_variable=", 
                                          sorting_variable)) |> 
  select(ID, month, premium_CIZ_CIZ = premium) |> 
  filter(ID %in% IDs_to_use) |> 
  filter(month %in% months_to_use) |> 
  collect()

timeseries_SIZ_SIZ <- open_dataset(paste0("Project_CRSP_changes/Data/full_timeseries_SIZ_SIZ/sorting_variable=", 
                                          sorting_variable)) |> 
  select(ID, month, premium_SIZ_SIZ = premium) |> 
  filter(ID %in% IDs_to_use) |> 
  filter(month %in% months_to_use) |> 
  collect()

if(nrow(timeseries_CIZ_CIZ) == 0 | nrow(timeseries_SIZ_SIZ) == 0) {
  stop(paste("---- ID", cluster_id, "has no data"))
}

timeseries_merged <- timeseries_CIZ_CIZ |> 
  full_join(timeseries_SIZ_SIZ,
            join_by(ID == ID,
                    month == month)) |> 
  mutate(raw_difference = (premium_CIZ_CIZ - premium_SIZ_SIZ) * 100) |> 
  select(-starts_with("premium_")) |> 
  left_join(sv_specific_grid,
            by = join_by(ID == ID))

# Time series
mad_timeseries <- timeseries_merged |> 
  group_by(month) |> 
  summarize(sorting_variable = unique(sorting_variable),
            difference_estimation = estimate_difference_significance(pick(-ID)),
            .groups = "drop")


# Save and disconnect -----------------------------------------------------
write_rds(
  mad_timeseries,
  paste0("Project_CRSP_changes/", results_path, "/test_", cluster_id, ".rds")
)
