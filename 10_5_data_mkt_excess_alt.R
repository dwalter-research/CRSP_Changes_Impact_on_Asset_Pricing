# Data download

# Packages ---------------------------------------------------------
library(tidyverse)
library(RSQLite)
library(arrow)


# Set up -----------------------------------------------------------
mkt_excess_alt_db <- dbConnect(
  SQLite(), 
  "Data/data_crsp_changes_for_pw.sqlite", 
  extended_types = TRUE
)

# Read special returns
mkt_excess_alt <- dbReadTable(mkt_excess_alt_db, "mkt_factor_replicated") |> 
  select(
    month, 
    mkt_excess_alt_SIZ = mkt_rf_siz, 
    mkt_excess_alt_CIZ = mkt_rf_ciz 
  )

# Store
mkt_excess_alt |> 
  write_feather("Data/cluster_mkt_excess_alt.feather")