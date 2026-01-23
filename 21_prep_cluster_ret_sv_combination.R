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
## Return database
data_crsp_changes_ret <- dbConnect(SQLite(), 
                                   return_database,
                                   extended_types = TRUE)

## Sorting variable database
data_crsp_changes_sv <- dbConnect(SQLite(), 
                                  sv_database,
                                  extended_types = TRUE)


# Data -------------------------------------------------------------
# ret: SIZ & sv: SIZ
# CRSP
crsp_monthly <- dbReadTable(data_crsp_changes_ret, "crsp_monthly") |> 
  select(permno, gvkey, month, ret_excess, mktcap_lag, exchange, industry)

# Sorting variables compustat quarterly
sorting_variables_COMP_q <- dbReadTable(data_crsp_changes_sv, 
                                        "sorting_variables_comp_q")

# Sorting variables compustat annual
sorting_variables_COMP_y <- dbReadTable(data_crsp_changes_sv, 
                                        "sorting_variables_comp_y")

# Sorting variables CRSP
sorting_variables_CRSP <- dbReadTable(data_crsp_changes_sv, 
                                      "sorting_variables_CRSP")


# Data with Fama & French  -----------------------------------------
# Merge data
data_FF <- crsp_monthly |> 
  mutate(sorting_date = month) |> 
  left_join(sorting_variables_COMP_y |> 
              mutate(sorting_date = floor_date(datadate, "year") %m+% months(18),
                     sv_date_COMP_y = sorting_date) |> 
              select(-month, -datadate), 
            by = c("gvkey", "sorting_date"))
  
# Fill variables and ensure timeliness of data
data_FF <- data_FF |> 
  arrange(permno, month) |> 
  group_by(permno, gvkey) |> 
  fill(starts_with("sv_"), starts_with("filter_")) |> 
  ungroup() |> 
  filter(sv_date_COMP_y > month %m-% months(12)) |> # filter to ensure data is not too old
  select(-sv_date_COMP_y, -sorting_date, -gvkey)

# Add CRSP filter
data_FF <- data_FF |> 
  left_join(sorting_variables_CRSP |>               
              mutate(month = month %m+% months(1)) |> 
              select(permno, month, starts_with("filter_")),
            by = c("permno", "month"))

# Check
if(data_FF |> distinct() |>  nrow() != nrow(data_FF)) stop("Data error!")


# Data with 1m lag -------------------------------------------------
# Merge data
data_1m <- crsp_monthly |> 
  mutate(sorting_date = month) |> 
  left_join(sorting_variables_COMP_y |> 
              mutate(sorting_date = floor_date(datadate, "month") %m+% months(3),
                     sv_date_COMP_y = sorting_date) |> 
              select(gvkey, sorting_date, sv_date_COMP_y, starts_with("filter_")), 
            by = c("gvkey", "sorting_date")) 

# Fill accounting variables and ensure timeliness of data
data_1m <- data_1m |> 
  arrange(permno, month) |> 
  group_by(permno, gvkey) |> 
  fill(starts_with("sv_"), starts_with("filter_")) |> 
  ungroup() |> 
  filter(sv_date_COMP_y > month %m-% months(12)) |> # filter to ensure data is not too old
  select(-sv_date_COMP_y, -sorting_date, -gvkey)

# Add CRSP variables and filter
data_1m <- data_1m |> 
  left_join(sorting_variables_CRSP |> 
              mutate(month = month %m+% months(1)) |> 
              select(permno, month, starts_with("sv_"), starts_with("filter_")),
            by = c("permno", "month"))

# Check
if(data_1m |> distinct() |> nrow() != nrow(data_1m)) stop("Data error!")


# Data with 3m lag -------------------------------------------------
# Merge data
data_3m <- crsp_monthly |> 
  mutate(sorting_date = month) |> 
  left_join(sorting_variables_COMP_y |> 
              mutate(sorting_date = floor_date(datadate, "month") %m+% months(3),
                     sv_date_COMP_y = sorting_date) |> 
              select(-month, -datadate), 
            by = c("gvkey", "sorting_date")) |> 
  left_join(sorting_variables_COMP_q |> 
              mutate(sorting_date = month %m+% months(3),
                     sv_date_COMP_q = sorting_date) |> 
              select(-month, -datadate), 
            by = c("gvkey", "sorting_date")) |>  
  left_join(sorting_variables_CRSP |> 
              mutate(sorting_date = month %m+% months(3),
                     sv_date_CRSP = sorting_date) |> 
              select(-month, -starts_with("filter_")), 
            by = c("permno", "sorting_date")) 


# Fill variables and ensure timeliness of data
data_3m <- data_3m |> 
  arrange(permno, month) |> 
  group_by(permno, gvkey) |>
  fill(starts_with("sv_"), starts_with("filter_")) |> 
  ungroup() |> 
  filter(sv_date_COMP_y > month %m-% months(12),
         sv_date_COMP_q > month %m-% months(12),
         sv_date_CRSP > month %m-% months(12)) |>  # filter to ensure data is not too old
  select(-sv_date_COMP_y, -sv_date_COMP_q, -sv_date_CRSP, -sorting_date, -gvkey) 

# Add CRSP filter
data_3m <- data_3m |>  
  left_join(sorting_variables_CRSP |> 
              mutate(month = month %m+% months(1)) |> 
              select(permno, month, starts_with("filter_")),
            by = c("permno", "month"))


# Check
if(data_3m |> distinct() |> nrow() != nrow(data_3m)) stop("Data error!")


# Data with 6m lag -------------------------------------------------
## 6m lag
data_6m <- crsp_monthly|> 
  mutate(sorting_date = month) |> 
  left_join(sorting_variables_COMP_y |> 
              mutate(sorting_date = floor_date(datadate, "month") %m+% months(6),
                     sv_date_COMP_y = sorting_date) |> 
              select(-month, -datadate), 
            by = c("gvkey", "sorting_date")) |> 
  left_join(sorting_variables_COMP_q |> 
              mutate(sorting_date = month %m+% months(6),
                     sv_date_COMP_q = sorting_date) |> 
              select(-month, -datadate), 
            by = c("gvkey", "sorting_date")) |>  
  left_join(sorting_variables_CRSP |> 
              mutate(sorting_date = month %m+% months(6),
                     sv_date_CRSP = sorting_date) |> 
              select(-month, -starts_with("filter_")), 
            by = c("permno", "sorting_date")) 

# Fill variables and ensure timeliness of data
data_6m <- data_6m |> 
  arrange(permno, month) |> 
  group_by(permno, gvkey) |>
  fill(starts_with("sv_"), starts_with("filter_")) |> 
  ungroup() |> 
  filter(sv_date_COMP_y > month %m-% months(12),
         sv_date_COMP_q > month %m-% months(12),
         sv_date_CRSP > month %m-% months(12)) |>  # filter to ensure data is not too old
  select(-sv_date_COMP_y, -sv_date_COMP_q, -sv_date_CRSP, -sorting_date, -gvkey) 

# Add CRSP filter
data_6m <- data_6m |>  
  left_join(sorting_variables_CRSP |> 
              mutate(month = month %m+% months(1)) |> 
              select(permno, month, starts_with("filter_")),
            by = c("permno", "month"))

# Check
if(data_6m |> distinct() |> nrow() != nrow(data_6m)) stop("Data error!")


# Save final data --------------------------------------------------
# Save data
data_FF |> write_feather(paste0("Data/cluster_data_FF_", data_name, ".feather"))
data_1m |> write_feather(paste0("Data/cluster_data_1m_", data_name, ".feather"))
data_3m |> write_feather(paste0("Data/cluster_data_3m_", data_name, ".feather"))
data_6m |> write_feather(paste0("Data/cluster_data_6m_", data_name, ".feather"))


# Disconnect --------------------------------------------------------------
dbDisconnect(data_crsp_changes_ret)
dbDisconnect(data_crsp_changes_sv)
