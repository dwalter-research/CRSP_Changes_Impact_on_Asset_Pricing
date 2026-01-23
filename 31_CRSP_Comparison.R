# Merge and prepare the two CRSP tapes for comparison


# Packages and Options ----------------------------------------------------
# Packages
library(tidyverse)
library(RSQLite)
library(dbplyr)
library(RPostgres)


# Data --------------------------------------------------------------------
# SQLite database
data_crsp_comparison <- dbConnect(SQLite(), 
                                 "Data/data_crsp_comparison.sqlite", 
                                 extended_types = TRUE)

data_crsp_changes <- dbConnect(SQLite(), 
                               "Data/data_crsp_changes.sqlite", 
                               extended_types = TRUE)

# Example parameters
example_permno <- 10107
example_month <- as.Date("2004-11-01")


# Monthly data ------------------------------------------------------------
# Load data
crsp_monthly_old <- dbReadTable(data_crsp_comparison, "crsp_monthly_old")
crsp_monthly_new <- dbReadTable(data_crsp_comparison, "crsp_monthly_new")

# Change variable structure
crsp_monthly_old <- crsp_monthly_old |> 
  select(permno, month, altprc, ret_excess, retx, vol, shrout, mktcap, exchange, industry, siccd, cusip, ticker, dlret) |> 
  mutate(prc_negative = (altprc < 0)) |> 
  mutate(prc = abs(altprc)) |> 
  rename_with(.cols = c(-permno, -month), ~ paste0(.x, "_old"))

crsp_monthly_new <- crsp_monthly_new |> 
  select(permno, month, prc, ret_excess, retx, vol, shrout, mktcap, exchange, industry, siccd, cusip, ticker) |> 
  rename_with(.cols = c(-permno, -month), ~ paste0(.x, "_new"))

# Combine data and compute differences
crsp_comparison_monthly <- crsp_monthly_old |> 
  full_join(crsp_monthly_new, by = join_by("permno", "month"))

rm(crsp_monthly_new, crsp_monthly_old)

# Differences
crsp_comparison_monthly <- crsp_comparison_monthly |> 
  mutate(prc_diff = prc_new - prc_old,
         ret_diff = ret_excess_new - ret_excess_old,
         retx_diff = retx_new - retx_old,
         vol_diff = vol_new - vol_old,
         shrout_diff = shrout_new - shrout_old,
         mktcap_diff = mktcap_new - mktcap_old) |> 
  mutate(across(ends_with("_diff"), abs)) |> 
  mutate(siccd = if_else(siccd_new == siccd_old, siccd_old, NA_integer_),
         exchange = if_else(exchange_new == exchange_old, exchange_old, NA_character_),
         cusip = if_else(cusip_new == cusip_old, cusip_old, NA_character_),
         ticker = if_else(ticker_new == ticker_old, ticker_old, NA_character_))

# Cut
crsp_comparison_monthly <- crsp_comparison_monthly |> 
  filter(month >= start_date & month <= end_date)

# Load delisting and distribution data 
delisting_distributions <- dbReadTable(data_crsp_comparison, "delisting_distributions")

# Join
crsp_comparison_monthly <- crsp_comparison_monthly |> 
  left_join(delisting_distributions, 
            by = join_by("permno", "month"),
            relationship = "many-to-one")

# Save 
crsp_comparison_monthly |>
  dbWriteTable(conn = data_crsp_comparison, 
               name = "crsp_comparison_monthly", 
               value = _,
               overwrite = TRUE)

crsp_comparison_monthly |>
  dbWriteTable(conn = data_crsp_changes, 
               name = "crsp_comparison_monthly", 
               value = _,
               overwrite = TRUE)

crsp_comparison_monthly |> 
  filter(permno == example_permno,
         month == example_month) |> 
  write_csv(file = "Data/monthly_comparison.csv")

rm(crsp_comparison_monthly, delisting_distributions)


# Daily data ------------------------------------------------------------
# Load data
crsp_daily_old <- dbReadTable(data_crsp_comparison, "crsp_daily_old")
crsp_daily_new <- dbReadTable(data_crsp_comparison, "crsp_daily_new")

# Change variable structure
crsp_daily_old <- crsp_daily_old |> 
  select(permno, date, prc, ret, retx, vol, shrout) |> 
  mutate(prc_negative = (prc < 0)) |> 
  mutate(prc = abs(prc)) |> 
  mutate(mktcap = shrout * prc) |> 
  rename_with(.cols = c(-permno, -date), ~ paste0(.x, "_old"))

crsp_daily_new <- crsp_daily_new |> 
  select(permno, date, prc = dlyprc, ret = dlyret, retx = dlyretx, vol = dlyvol, shrout) |> 
  mutate(mktcap = shrout * prc) |> 
  rename_with(.cols = c(-permno, -date), ~ paste0(.x, "_new"))


# Combine data and compute differences
crsp_comparison_daily <- crsp_daily_old |> 
  full_join(crsp_daily_new, by = join_by("permno", "date"))

rm(crsp_daily_old, crsp_daily_new)

# Differences
crsp_comparison_daily <- crsp_comparison_daily |> 
  mutate(prc_diff = prc_new - prc_old,
         ret_diff = ret_new - ret_old,
         retx_diff = retx_new - retx_old,
         vol_diff = vol_new - vol_old,
         shrout_diff = shrout_new - shrout_old,
         mktcap_diff = mktcap_new - mktcap_old) |> 
  mutate(across(ends_with("_diff"), abs))

# Cut
crsp_comparison_daily <- crsp_comparison_daily |> 
  filter(date >= start_date & date <= end_date)

# Save 
crsp_comparison_daily |>
  dbWriteTable(conn = data_crsp_comparison, 
               name = "crsp_comparison_daily", 
               value = _,
               overwrite = TRUE)

crsp_comparison_daily |>
  dbWriteTable(conn = data_crsp_changes, 
               name = "crsp_comparison_daily", 
               value = _,
               overwrite = TRUE)

crsp_comparison_daily |> 
  mutate(month = floor_date(date, "month")) |> 
  filter(permno == example_permno,
         month == example_month) |> 
  write_csv(file = "Data/daily_comparison.csv")

rm(crsp_comparison_daily)

# Delisting data ----------------------------------------------------------
crsp_delistings <- dbReadTable(data_crsp_comparison, "crsp_delistings")

crsp_delistings |>
  dbWriteTable(conn = data_crsp_changes, 
               name = "crsp_delistings", 
               value = _,
               overwrite = TRUE)


# Compustat and link ------------------------------------------------------
ccmxpf_linktable <- dbReadTable(data_crsp_comparison, "ccmxpf_linktable")

ccmxpf_linktable |> 
  dbWriteTable(conn = data_crsp_changes, 
               name = "ccmxpf_linktable", 
               value = _,
               overwrite = TRUE)

compustat <- dbReadTable(data_crsp_comparison, "compustat")

# Only years with available data from CRSP
compustat <- compustat |> 
  inner_join(ccmxpf_linktable, by = join_by("gvkey"),
             relationship = "many-to-many") |> 
  filter(datadate >= linkdt & datadate <= linkenddt) |> 
  select(-linkdt, -linkenddt)

compustat |> 
  dbWriteTable(conn = data_crsp_changes, 
               name = "compustat", 
               value = _,
               overwrite = TRUE)


# Disconnect --------------------------------------------------------------
# Disconnect
dbDisconnect(data_crsp_comparison)
dbDisconnect(data_crsp_changes)
