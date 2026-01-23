# Data download

# Packages ---------------------------------------------------------
library(tidyverse)
library(RSQLite)
library(dbplyr)
library(RPostgres)


# Set up -----------------------------------------------------------
# Main SQLite database
data_crsp_changes_CIZ_new_m <- dbConnect(
  SQLite(), 
  "Data/data_crsp_changes_CIZ_new_m.sqlite", 
  extended_types = TRUE
)

# Old Database connection
data_crsp_changes_CIZ_main <- dbConnect(
  SQLite(), 
  "Data/data_crsp_changes_CIZ.sqlite", 
  extended_types = TRUE
)

# Special Database connection
special_new_m_rets <- dbConnect(
  SQLite(), 
  "Data/data_crsp_changes_for_pw.sqlite", 
  extended_types = TRUE
)

# Read special returns
crsp_monthly_new_m_returns <- dbReadTable(special_new_m_rets, "monthly_returns") |> 
  select(permno, month, ret_excess_new_m)


# Fama & French 5 factors (monthly) --------------------------------
# Load
factors_ff_monthly <- dbReadTable(data_crsp_changes_CIZ_main, "factors_ff_monthly")

# Store
factors_ff_monthly |>
  dbWriteTable(conn = data_crsp_changes_CIZ_new_m, 
               name = "factors_ff_monthly", 
               value = _,
               overwrite = TRUE)


# Fama & French factors (daily) ------------------------------------
# Load
factors_ff_daily <- dbReadTable(data_crsp_changes_CIZ_main, "factors_ff_daily")

# Store
factors_ff_daily |>
  dbWriteTable(conn = data_crsp_changes_CIZ_new_m, 
               name = "factors_ff_daily", 
               value = _,
               overwrite = TRUE)


# Q factors --------------------------------------------------------
# Load
factors_q_monthly <- dbReadTable(data_crsp_changes_CIZ_main, "factors_q_monthly")

# Store
factors_q_monthly |>
  dbWriteTable(conn = data_crsp_changes_CIZ_new_m, 
               name = "factors_q_monthly", 
               value = _,
               overwrite = TRUE)


# CRSP Monthly -----------------------------------------------------
# Load
crsp_monthly <- dbReadTable(data_crsp_changes_CIZ_main, "crsp_monthly")

# Replace returns with payday returns
crsp_monthly <- crsp_monthly |>
  left_join(crsp_monthly_new_m_returns, by = c("permno", "month")) |>
  mutate(ret_excess = ret_excess_new_m) |>
  select(-ret_excess_new_m) |> 
  drop_na(ret_excess)

# Save 
crsp_monthly |>
  dbWriteTable(conn = data_crsp_changes_CIZ_new_m, 
               name = "crsp_monthly", 
               value = _,
               overwrite = TRUE)

rm(crsp_monthly_new_m_returns)


# CRSP Daily -------------------------------------------------------
# Load
crsp_daily <- dbReadTable(data_crsp_changes_CIZ_main, "crsp_daily")

# Store
crsp_daily |>
  dbWriteTable(data_crsp_changes_CIZ_new_m, 
               "crsp_daily", 
               value = _, 
               overwrite = TRUE)

# Free memory
rm(crsp_daily)


# Compustat Annual -------------------------------------------------
# Load
compustat <- dbReadTable(data_crsp_changes_CIZ_main, "compustat")

# Save
compustat |>
  dbWriteTable(conn = data_crsp_changes_CIZ_new_m, 
               name = "compustat", 
               value = _,
               overwrite = TRUE)


# Compustat Quarter ------------------------------------------------
# Load
compustat_quarterly <- dbReadTable(data_crsp_changes_CIZ_main, "compustat_quarterly")

# Save
compustat_quarterly |>
  dbWriteTable(conn = data_crsp_changes_CIZ_new_m, 
               name = "compustat_quarterly", 
               value = _,
               overwrite = TRUE)


# CRSP Compustat link ----------------------------------------------
# GVKEY already in CRSP monthly


# CBOE Index -------------------------------------------------------
# Load
cboe_data <- dbReadTable(data_crsp_changes_CIZ_main, "cboe_data")

# Save 
cboe_data |>
  dbWriteTable(conn = data_crsp_changes_CIZ_new_m, 
               name = "cboe_data", 
               value = _,
               overwrite = TRUE)

# Clear memory
rm(cboe_data)


# NBER recession periods -------------------------------------------
# Load
nber_recession <- dbReadTable(data_crsp_changes_CIZ_main, "nber_recession")

# Store
nber_recession |>
  dbWriteTable(conn = data_crsp_changes_CIZ_new_m, 
               name = "nber_recession", 
               value = _,
               overwrite = TRUE)

rm(nber_recession)


# Pastor and Stambaugh liquidity series ----------------------------
# Load
liquidity_data <- dbReadTable(data_crsp_changes_CIZ_main, "liquidity_data")

# Store
liquidity_data |> dbWriteTable(conn = data_crsp_changes_CIZ_new_m, 
                               name = "liquidity_data", 
                               value = _,
                               overwrite = TRUE)

# Load
factors_liq <- dbReadTable(data_crsp_changes_CIZ_main, "factors_liq")

# Store
factors_liq |> dbWriteTable(conn = data_crsp_changes_CIZ_new_m, 
                            name = "factors_liq", 
                            value = _,
                            overwrite = TRUE)

rm(liquidity_data, factors_liq)


# Momentum factor --------------------------------------------------
# Load
factors_mom <- dbReadTable(data_crsp_changes_CIZ_main, "factors_mom")

# Store
factors_mom |>
  dbWriteTable(conn = data_crsp_changes_CIZ_new_m, 
               name = "factors_mom", 
               value = _,
               overwrite = TRUE)


# Disconnect --------------------------------------------------------------
dbDisconnect(data_crsp_changes_CIZ_new_m)
dbDisconnect(data_crsp_changes_CIZ_main)
dbDisconnect(special_new_m_rets)