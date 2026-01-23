# Combine the results of the portfolio sorts


# Packages and Options ----------------------------------------------------
library(tidyverse)
library(RSQLite)
library(dbplyr)
library(RPostgres)


# Databases ---------------------------------------------------------------
# Comparison database for results
data_crsp_changes <- dbConnect(SQLite(), 
                               "Data/data_crsp_changes.sqlite", 
                               extended_types = TRUE)


# Data combination --------------------------------------------------------
# Premia results
data_premium_results_SIZ_SIZ <- dbReadTable(data_crsp_changes, "data_premium_results_SIZ_SIZ")
data_premium_results_CIZ_CIZ <- dbReadTable(data_crsp_changes, "data_premium_results_CIZ_CIZ")
data_premium_results_CIZ_payret <- dbReadTable(data_crsp_changes, "data_premium_results_CIZ_payret")
data_premium_results_CIZ_new_m <- dbReadTable(data_crsp_changes, "data_premium_results_CIZ_new_m")

# Check ID match
IDs_new_modified <- data_premium_results_CIZ_payret |> 
  select(ID, n_portfolios_main:sorting_variable) |> 
  arrange(ID) |> 
  mutate(n_portfolios_secondary = replace_na(n_portfolios_secondary, -1))

IDs_new <- data_premium_results_CIZ_CIZ |> 
  select(ID, n_portfolios_main:sorting_variable) |> 
  arrange(ID) |> 
  mutate(n_portfolios_secondary = replace_na(n_portfolios_secondary, -1))

IDs_new_m <- data_premium_results_CIZ_new_m |> 
  select(ID, n_portfolios_main:sorting_variable) |> 
  arrange(ID) |> 
  mutate(n_portfolios_secondary = replace_na(n_portfolios_secondary, -1))

IDs_original <- data_premium_results_SIZ_SIZ |> 
  select(ID, n_portfolios_main:sorting_variable) |> 
  arrange(ID) |> 
  mutate(n_portfolios_secondary = replace_na(n_portfolios_secondary, -1))

## Check
stopifnot("IDs have to match" = all(IDs_new == IDs_original))

## Remove
rm(IDs_new, IDS_new_m, IDs_original, IDs_new_modified)

# Trim columns
data_premium_results_CIZ_CIZ <- data_premium_results_CIZ_CIZ |> 
  select(-ends_with("_FF5"), -ends_with("_q5"), -p, -sorting_variable) |> 
  rename_with(.cols = mean:t_CAPM, ~ paste0(.x, "_CIZ_CIZ"))

# Also remove overhead
data_premium_results_SIZ_SIZ <- data_premium_results_SIZ_SIZ |> 
  select(-ends_with("_FF5"), -ends_with("_q5"), -p) |> 
  select(-(n_portfolios_main:sorting_variable), -(group:SV_order)) |> 
  rename_with(.cols = -ID, ~ paste0(.x, "_SIZ_SIZ"))

data_premium_results_CIZ_payret <- data_premium_results_CIZ_payret |> 
  select(-ends_with("_FF5"), -ends_with("_q5"), -p) |> 
  select(-(n_portfolios_main:sorting_variable), -(group:SV_order)) |> 
  rename_with(.cols = -ID, ~ paste0(.x, "_CIZ_payret"))

data_premium_results_CIZ_new_m <- data_premium_results_CIZ_new_m |> 
  select(-ends_with("_FF5"), -ends_with("_q5"), -p) |> 
  select(-(n_portfolios_main:sorting_variable), -(group:SV_order)) |> 
  rename_with(.cols = -ID, ~ paste0(.x, "_CIZ_new_m"))

# Merge
sort_comparison <- data_premium_results_CIZ_CIZ |> 
  left_join(data_premium_results_SIZ_SIZ, by = join_by("ID"), relationship  = "one-to-one") |>
  left_join(data_premium_results_CIZ_payret, by = join_by("ID"), relationship  = "one-to-one") |>
  left_join(data_premium_results_CIZ_new_m, by = join_by("ID"), relationship  = "one-to-one")


# Computing differences ---------------------------------------------------
sort_comparison <- sort_comparison |> 
  mutate(mean_diff = mean_CIZ_CIZ - mean_SIZ_SIZ,
         mean_diff_modified =  mean_CIZ_CIZ - mean_CIZ_payret,
         mean_diff_new_m =  mean_CIZ_new_m - mean_SIZ_SIZ,
         se_diff = se_CIZ_CIZ - se_SIZ_SIZ,
         se_diff_modified = se_CIZ_CIZ - se_CIZ_payret,
         se_diff_new_m = se_CIZ_new_m - se_SIZ_SIZ,
         t_diff = t_CIZ_CIZ - t_SIZ_SIZ,
         t_diff_modified = t_CIZ_CIZ - t_CIZ_payret,
         t_diff_new_m = t_CIZ_new_m - t_SIZ_SIZ,
         skew_diff = skew_CIZ_CIZ - skew_SIZ_SIZ,
         skew_diff_modified = skew_CIZ_CIZ - skew_CIZ_payret,
         skew_diff_new_m = skew_CIZ_new_m - skew_SIZ_SIZ,
         kurtosis_diff = kurtosis_CIZ_CIZ - kurtosis_SIZ_SIZ,
         kurtosis_diff_modified = kurtosis_CIZ_CIZ - kurtosis_CIZ_payret,
         kurtosis_diff_new_m = kurtosis_CIZ_new_m - kurtosis_SIZ_SIZ,
         alpha_CAPM_diff = alpha_CAPM_CIZ_CIZ - alpha_CAPM_SIZ_SIZ,
         alpha_CAPM_diff_modified = alpha_CAPM_CIZ_CIZ - alpha_CAPM_CIZ_payret,
         alpha_CAPM_diff_new_m = alpha_CAPM_CIZ_new_m - alpha_CAPM_SIZ_SIZ,
         t_CAPM_diff = t_CAPM_CIZ_CIZ - t_CAPM_SIZ_SIZ, 
         t_CAPM_diff_modified = t_CAPM_CIZ_CIZ - t_CAPM_CIZ_payret, 
         t_CAPM_diff_new_m = t_CAPM_CIZ_new_m - t_CAPM_SIZ_SIZ,) # Included beta CAPM in the past w/o use


# Save and disconnect -----------------------------------------------------
# Save 
sort_comparison |>
  dbWriteTable(conn = data_crsp_changes, 
               name = "sort_comparison", 
               value = _,
               overwrite = TRUE)

# Disconnect
dbDisconnect(data_crsp_changes)
