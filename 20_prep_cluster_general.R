# Compute portfolio sorts
## The cluster prep avoids using an sqlite database on the cluster
## Instead, we save a Rdata files
## Functions and computations are in 21_portfolio_sorts_cluster.R

# Setup ------------------------------------------------------------
# Packages 
library(tidyverse)
library(RSQLite)
library(arrow)

# Access Databases
## SIZ
data_crsp_changes_SIZ <- dbConnect(SQLite(), 
                                   "Data/data_crsp_changes_SIZ.sqlite", 
                                   extended_types = TRUE)

## CIZ
data_crsp_changes_CIZ <- dbConnect(SQLite(), 
                                   "Data/data_crsp_changes_CIZ.sqlite", 
                                   extended_types = TRUE)

## Other
data_crsp_changes <- dbConnect(SQLite(), 
                               "Data/data_crsp_changes.sqlite", 
                               extended_types = TRUE)


# Factor data ------------------------------------------------------
# Fama french 5 factors
factors_ff_monthly <- dbReadTable(data_crsp_changes_SIZ, "factors_ff_monthly")

# Q factors
factors_q_monthly <- dbReadTable(data_crsp_changes_SIZ, "factors_q_monthly")

# Liquidity factor
factors_liq <- dbReadTable(data_crsp_changes_SIZ, "factors_liq")

# Momentum factor
factors_mom <- dbReadTable(data_crsp_changes_SIZ, "factors_mom")

# Merge FF and Q factor data
factors_monthly <- factors_ff_monthly |> 
  left_join(factors_q_monthly, by = c("month"))

# Save for cluster
write_feather(factors_monthly, "Data/cluster_factors.feather")

# Merge additional factors
factors_additional <- factors_liq |> 
  inner_join(factors_mom, by = "month")

# Save for cluster
write_feather(factors_additional, "Data/cluster_factors_add.feather")


# Direction data ----------------------------------------------------------
# Direction of the premium
direction_hml_portfolio <- dbReadTable(data_crsp_changes, "direction_hml_portfolio")

# Save for cluster
write_feather(direction_hml_portfolio, "Data/cluster_direction.feather")


# Disconnect --------------------------------------------------------------
dbDisconnect(data_crsp_changes_SIZ)
dbDisconnect(data_crsp_changes_CIZ)
dbDisconnect(data_crsp_changes)
