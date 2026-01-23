# Decision nodes
# We specify all decision nodes and their respective levels here
# Additionally, we map decision nodes to names appearing in the paper

# Packages ---------------------------------------------------------
library(tidyverse)
library(RSQLite)
library(arrow)

# Access Database 
data_crsp_changes_SIZ <- dbConnect(SQLite(), 
                                   "Data/data_crsp_changes_SIZ.sqlite", 
                                   extended_types = TRUE)

data_crsp_changes <- dbConnect(SQLite(), 
                               "Data/data_crsp_changes.sqlite", 
                               extended_types = TRUE)


# Transfer NBER recession ------------------------------------------
nber_recession <- dbReadTable(data_crsp_changes_SIZ, "nber_recession")

nber_recession |> 
  dbWriteTable(conn = data_crsp_changes,
               name = "nber_recession",
               value = _,
               overwrite = TRUE)


# Data on SVs ------------------------------------------------------
# Sorting variables compustat 
## Quarterly 
sv_comp_q <- dbReadTable(data_crsp_changes_SIZ, "sorting_variables_comp_q") |> 
  select(starts_with("sv_")) |> 
  colnames()

## Yearly
sv_comp_y <- dbReadTable(data_crsp_changes_SIZ, "sorting_variables_comp_y") |> 
  select(starts_with("sv_")) |> 
  colnames()

# Sorting variables CRSP
sv_CRSP <- dbReadTable(data_crsp_changes_SIZ, "sorting_variables_CRSP") |> 
  select(starts_with("sv_")) |> 
  colnames()

# Combined
available_sorting_variables <- c(sv_CRSP, sv_comp_q, sv_comp_y)


# Specification grid -----------------------------------------------
# Create grid
setup_grid <- expand_grid(n_portfolios_main = c(5, 10),
                          n_portfolios_secondary = c(2, 5),
                          exchanges = c("NYSE", "NYSE|NASDAQ|AMEX"),
                          value_weighted = c(TRUE, FALSE),
                          sorting_method = c("single", "dbl_ind", "dbl_dep"),
                          formation_time = c("monthly", "FF"),
                          include_financials = c(TRUE, FALSE),
                          include_utilities = c(TRUE, FALSE),
                          drop_smallNYSE_at = c(0, 0.1, 0.2),
                          drop_price_at = c(0, 1, 5),
                          drop_stock_age_at = c(0, 2),
                          drop_earnings = c(TRUE, FALSE),
                          drop_bookequity = c(TRUE, FALSE),
                          sv_lag = c("1m", "3m", "6m", "FF"),
                          sorting_variable = available_sorting_variables)

## Remove information on double sorting for univariate sorts
setup_grid <- setup_grid |> 
  filter(!(sorting_method == "single" & n_portfolios_secondary > 2)) |> 
  mutate(n_portfolios_secondary = case_when(sorting_method == "single" ~ NA_real_, 
                                            TRUE ~ n_portfolios_secondary))

## Remove formation time for monthly and quarterly sorting variables
setup_grid <- setup_grid |> 
  mutate(sv_accounting = sorting_variable %in% sv_comp_y,
         formation_time = case_when(sv_accounting ~ formation_time,
                                    !sv_accounting ~ "monthly")) |> 
  select(-sv_accounting) |> 
  distinct()

## Remove unused lags
setup_grid <- setup_grid |>
  filter(!(sorting_variable %in% sv_CRSP & sv_lag == "FF")) |> # CRSP variables only get lags 1m, 3m, or 6m
  filter(!(sorting_variable %in% sv_comp_q & sv_lag %in% c("1m", "FF"))) |> # Quarterly data only gets lags 3m or 6m
  filter(!(sorting_variable %in% sv_comp_y & sv_lag == "1m")) # Annual variables only get 3m, 6m, or FF
  
## Resort and add index
setup_grid <- setup_grid |> 
  arrange(sv_lag, sorting_variable) |> 
  rowid_to_column(var = "ID")

# Save grid
write_feather(setup_grid, "Data/cluster_grid.feather")


# Small grid (for ret in construction) ------------------------------------
setup_grid_small <- read_feather("Data/cluster_grid.feather")

construction_sv <- c("sv_csi", "sv_adm", "sv_kzi", "sv_rdm", "sv_rer",
                     "sv_ww", "sv_abr", "sv_mom", "sv_rmom", "sv_52w",
                     "sv_z", "sv_me", "sv_ami", "sv_beta", "sv_bfp",
                     "sv_dtv", "sv_iskew", "sv_ivol", "sv_mdr", "sv_srev",
                     "sv_tur", "sv_rev", "sv_am", "sv_bm", "sv_cfm",
                     "sv_dm", "sv_ebm", "sv_em", "sv_ndm", "sv_npy",
                     "sv_ocm", "sv_sm")

crsp_ret_sv <- c("sv_csi", "sv_mom", "sv_rmom", "sv_beta", "sv_srev", "sv_rev")

setup_grid_small <- setup_grid_small |> 
  filter(sorting_variable %in% construction_sv)

stopifnot(length(construction_sv) == length(unique(setup_grid_small$sorting_variable)))

# Save grid
write_feather(setup_grid_small, "Data/cluster_grid_small.feather")

# Save SV info
construction_sv |> 
  as_tibble() |> 
  dbWriteTable(conn = data_crsp_changes, 
               name = "construction_sv", 
               value = _, 
               overwrite = TRUE)

crsp_ret_sv |> 
  as_tibble() |> 
  dbWriteTable(conn = data_crsp_changes, 
               name = "crsp_ret_sv", 
               value = _, 
               overwrite = TRUE)


# Decision nodes mapping -------------------------------------------
# Create nodes and names (the node order based on mads is now hard-coded for flexibility)
mapping_nodes <- tibble(node = c("n_portfolios_main",
                                 "value_weighted",
                                 "sorting_method",
                                 "formation_time",
                                 "include_financials",
                                 "include_utilities",
                                 "drop_smallNYSE_at",
                                 "drop_price_at",
                                 "drop_stock_age_at",
                                 "n_portfolios_secondary",
                                 "drop_earnings",
                                 "drop_bookequity",
                                 "sv_lag",
                                 "exchanges"),
                        node_name = c("BP: Quantiles (main)",
                                      "Weighting scheme",
                                      "Double sort",
                                      "Rebalancing",
                                      "Financials",
                                      "Utilities",
                                      "Size exclusion",
                                      "Price exclusion",
                                      "Stock-age exclusion",
                                      "BP: Quantiles (second)",
                                      "Negative earnings",
                                      "Negative book equity",
                                      "Sorting variable lag",
                                      "BP: Exchanges"),
                        node_order = c(10,
                                      14,
                                      11,
                                      9,
                                      2,
                                      3,
                                      1,
                                      7,
                                      6,
                                      12,
                                      5,
                                      4,
                                      8,
                                      13),
                        node_order_mad = c(1,
                                       2,
                                       8,
                                       10,
                                       7,
                                       11,
                                       4,
                                       13,
                                       12,
                                       9,
                                       3,
                                       14,
                                       5,
                                       6)) |> 
  arrange(node_order_mad)

# Save
mapping_nodes |> 
  dbWriteTable(conn = data_crsp_changes, 
               name = "mapping_nodes", 
               value = _, 
               overwrite = TRUE)


# Disconnect --------------------------------------------------------------
dbDisconnect(data_crsp_changes)
dbDisconnect(data_crsp_changes_SIZ)
