# Download basic data to investigate changes in CRSP

# Packages ---------------------------------------------------------
library(tidyverse)
library(RSQLite)
library(dbplyr)
library(RPostgres)
library(frenchdata)


# Old version ------------------------------------------------------
# SQLite database
data_crsp_comparison <- dbConnect(SQLite(), 
                                  "Data/data_crsp_comparison.sqlite", 
                                  extended_types = TRUE)

# WRDS connection
wrds <- dbConnect(
  Postgres(),
  host = "wrds-pgdata.wharton.upenn.edu",
  dbname = "wrds",
  port = 9737,
  sslmode = "require",
  user = Sys.getenv("user"), # put your information here
  password = Sys.getenv("password") # put your information here
)


# Fama & French 5 factors (monthly) --------------------------------
# Load
factors_ff_monthly <- download_french_data("Fama/French 3 Factors")$subsets$data[[1]] |>
  janitor::clean_names() 

# Manipulate
factors_ff_monthly <- factors_ff_monthly |>
  transmute(
    month = floor_date(ymd(paste0(date, "01")), "month"),
    mkt_excess = as.numeric(mkt_rf) / 100,
    smb = as.numeric(smb) / 100,
    hml = as.numeric(hml) / 100,
    rf = as.numeric(rf) / 100
  ) |>
  filter(month >= start_date & month <= end_date)

# Store
factors_ff_monthly |>
  dbWriteTable(conn = data_crsp_comparison, 
               name = "factors_ff_monthly", 
               value = _,
               overwrite = TRUE)


# Fama & French factors (daily) ------------------------------------
# Load
factors_ff_daily <- download_french_data("Fama/French 3 Factors [Daily]")$subsets$data[[1]] |>
  janitor::clean_names() 

# Manipulate
factors_ff_daily <- factors_ff_daily |>
  transmute(
    date = ymd(date),
    rf = as.numeric(rf) / 100,
    mkt_excess = as.numeric(mkt_rf) / 100,
    smb = as.numeric(smb) / 100,
    hml = as.numeric(hml) / 100
  ) |>
  filter(date >= start_date & date <= end_date)

# Store
factors_ff_daily |>
  dbWriteTable(conn = data_crsp_comparison, 
               name = "factors_ff_daily", 
               value = _,
               overwrite = TRUE)


# CPI Data from FRED -------------------------------------------
# Link (alternative: Tidyquant)
cpi_link <- 
  "https://fred.stlouisfed.org/graph/fredgraph.csv?bgcolor=%23e1e9f0&chart_type=line&drp=0&fo=open%20sans&graph_bgcolor=%23ffffff&height=450&mode=fred&recession_bars=on&txtcolor=%23444444&ts=12&tts=12&width=1140&nt=0&thu=0&trc=0&show_legend=yes&show_axis_titles=yes&show_tooltip=yes&id=CUUR0000SA0R&scale=left&cosd=1913-01-01&coed=2024-08-01&line_color=%234572a7&link_values=false&line_style=solid&mark_type=none&mw=3&lw=2&ost=-99999&oet=99999&mma=0&fml=a&fq=Monthly&fam=avg&fgst=lin&fgsnd=2020-02-01&line_index=1&transformation=lin&vintage_date=2024-09-30&revision_date=2024-09-30&nd=1913-01-01"

# Download and manipulation
cpi_data <- read_csv(cpi_link) |>
  mutate(month = floor_date(observation_date, "month")) |>
  rename(cpi = CUUR0000SA0R) |>
  select(month, cpi) 

# Store
cpi_data |>
  dbWriteTable(conn = data_crsp_comparison, 
               name = "cpi_data", 
               value = _,
               overwrite = TRUE)

rm(cpi_data, cpi_link)


# NBER recession periods -------------------------------------------
# Link (alternative: Tidyquant)
nber_recession_link <- 
  "https://fred.stlouisfed.org/graph/fredgraph.csv?bgcolor=%23e1e9f0&chart_type=line&drp=0&fo=open%20sans&graph_bgcolor=%23ffffff&height=450&mode=fred&recession_bars=off&txtcolor=%23444444&ts=12&tts=12&width=1168&nt=0&thu=0&trc=0&show_legend=yes&show_axis_titles=yes&show_tooltip=yes&id=USREC&scale=left&cosd=1854-12-01&coed=2023-02-01&line_color=%234572a7&link_values=false&line_style=solid&mark_type=none&mw=3&lw=2&ost=-99999&oet=99999&mma=0&fml=a&fq=Monthly&fam=avg&fgst=lin&fgsnd=2020-02-01&line_index=1&transformation=lin&vintage_date=2023-03-03&revision_date=2023-03-03&nd=1854-12-01"

# Download and manipulation
nber_recession <- read_csv(nber_recession_link) |>
  mutate(month = floor_date(observation_date, "month")) |>
  rename(rec_indicator = USREC) |>
  select(month, rec_indicator) 

# Store
nber_recession |>
  dbWriteTable(conn = data_crsp_comparison, 
               name = "nber_recession", 
               value = _,
               overwrite = TRUE)

rm(nber_recession)


# Delisting information ---------------------------------------------------
delisting_db <- tbl(wrds, in_schema("crsp", "stkdelists")) |>
  collect() |> 
  filter(delistingdt >= start_date) |> 
  filter(delistingdt <= end_date)

delisting_db |> 
  dbWriteTable(conn = data_crsp_comparison, 
               name = "crsp_delistings", 
               value = _, 
               overwrite = TRUE)

rm(delisting_db)


# Distributions ----------------------------------------------------
msf_distribution <- tbl(wrds, in_schema("crsp", "dse"))

crsp_distribution <- msf_distribution |>
  filter(date >= start_date & date <= end_date) |>
  collect() 

crsp_distribution |> dbWriteTable(conn = data_crsp_comparison, 
                                  name = "crsp_distribution", 
                                  value = _, 
                                  overwrite = TRUE)

rm(msf_distribution, crsp_distribution)


# Compustat Annual -------------------------------------------------
# Load
compustat <- tbl(wrds, in_schema("comp", "funda")) |>
  filter(
    indfmt == "INDL" &
      datafmt == "STD" &
      consol == "C" &
      datadate >= start_date & datadate <= end_date
  ) |>
  select(
    gvkey, # Firm identifier
    datadate, # Date of the accounting data
    act, # Current assets
    ajex, # stock adjustment factor
    am, # amortization of intangibles 
    ao, # other long-term assets 
    at, # Total assets
    ap, # accounts payable 
    apalch, # change in accounts payable and accrued liabilities
    capx, # Capital expenditure
    capxv, # capital expenditure in property, plant and equipment
    ceq, # Total common/ordinary equity
    che, # cash and short term investment
    cogs, # Cost of Goods Sold
    cdvc, # Cash Dividends on Common Stock
    csho, # Common Shares Outstanding
    dcvt, # convertible debt 
    dltt, # long-term debt
    dlc, # Debt in Current Liabilities - Total
    dlcch, # Net changes in current debt 
    dltis, # Cash proceeds from the issuance of long-term debt 
    dltr, # long-term debt reductions 
    dd1, # Long-Term Debt Due in One Year
    dd2, #Long-term Debt due in second year
    dd3, #Long-term Debt due in third year
    dd4, #Long-term Debt due in fourth year
    dd5, #Long-term Debt due in fifth year
    dm, # mortgages and other secured debt
    dp, # Depreciation and Amortization (DP)
    drc, # Current deferred revenues
    drlt, # Long term deferred revenues
    dp, # depriciation
    dv, # Cash Dividends(Cash Flow)
    dvc, # dividends on common stock
    dvp, # dividends 
    dvpa, # dividends in arrears
    dvpsx_f, # cash dividends 
    emp, # Employees
    epspx, # earnings per share
    fatb, # building cost
    fatl, # leases cost
    fincf, # financing cash flows
    fopt, # funds from operations
    gdwl, # Goodwill 
    gp, # Gross Profit (Loss)
    ib, # income before extraordinary items 
    intan, # intangibles
    invch, # change in inventory 
    invt, # Inventory
    invfg, # inventory of finished goods 
    ivncf, # investing cash flows
    itcb, # Investment tax credit
    ivao, # long term investments
    ivpt, # Investments - Permanent - Total
    ivst, # Short-term Investments - Total
    lct, # Current liabilities
    lo, # other long-term liabilities 
    lt, # Total liabilities
    mib, # minority interest
    ni, # Net income
    oancf, # net cash flow from operations
    ob, # order backlog
    oibdp, # Operating income before depreciation
    oiadp, # Earnings before interest and taxes 
    pi, # funds provided from opperations
    ppegt, # Property, Plant and Equipment - Total (Gross),
    ppenb, # buildings
    ppenls, # capital leases
    ppent, # property, plant and equipment
    pstkrv, # Preferred stock redemption value
    pstkl, # Preferred stock liquidating value
    pstk, # Preferred stock par value
    prstkc, # Purchase of Common and Preferred Stock (PRSTKC)
    prcc_f, # price close
    re, # Retained earnings 
    recch, # change in accounts receivable 
    rect, # Accounts receivable
    revt, # Revenue - Total
    sale, # Sales/Turnover (Net)
    seq, # Stockholders' equity
    sstk, # Sale of Common and Preferred Stock (SSTK)
    tstkp, # preferred treasury stocks 
    txditc, # Deferred taxes and investment tax credit
    txdi, # deferred taxes
    txdb, # Deferred taxes
    txp, # taxes payable
    txt, # total income taxes 
    wcap, # working capital 
    xacc, # accrued expenses
    xad, # advertising expenses
    xint, # Interest and Related Expense - Total
    xlr,  # Staff Expense - Total
    xpp,  # Prepaid expenses 
    xrd, # R&D expenses
    xsga # Selling, General and Administrative Expense
  ) |>
  collect()

# Manipulate
compustat <- compustat |>
  mutate(year = year(datadate),
         month = floor_date(datadate, "month")) |>
  group_by(gvkey, year) |>
  filter(datadate == max(datadate)) |>
  ungroup()

# Check for duplicates
## datadate
compustat |> 
  distinct(gvkey, datadate) |> 
  nrow() == nrow(compustat) # Check if distinct observations = starting number

## year
compustat |> 
  distinct(gvkey, year) |> 
  nrow() == nrow(compustat) # Check if distinct observations = starting number

## month
compustat |> 
  distinct(gvkey, month) |> 
  nrow() == nrow(compustat) # Check if distinct observations = starting number

# Replace negative values of sales, total assets, capital expenditure and inventory with zero
compustat <- compustat |> 
  mutate(sale = if_else(sale < 0, NA_real_, sale),
         at = if_else(at < 0, NA_real_, at),
         capx = if_else(capx < 0, NA_real_, capx),
         invt = if_else(invt < 0, NA_real_, invt))

# Save
compustat |>
  dbWriteTable(conn = data_crsp_comparison, 
               name = "compustat", 
               value = _,
               overwrite = TRUE)

rm(compustat)


# CRSP Monthly Old data ---------------------------------------------------
# Load
## Returns
msf_db <- tbl(wrds, in_schema("crsp", "msf"))

## Names
msenames_db <- tbl(wrds, in_schema("crsp", "msenames"))

## Delisting
msedelist_db <- tbl(wrds, in_schema("crsp", "msedelist"))

## Stock market indices
msi_db <- tbl(wrds, in_schema("crsp", "msi"))

# CRSP
crsp_monthly <- msf_db |>
  filter(date >= start_date & date <= end_date) |>
  inner_join(msenames_db |>
               filter(shrcd %in% c(10, 11)) |>
               select(permno, ncusip, exchcd, siccd, comnam, ticker, shrcls, namedt, nameendt), by = c("permno")) |>
  filter(date >= namedt & date <= nameendt) |>
  mutate(month = floor_date(date, "month")) |>
  left_join(msedelist_db |>
              select(permno, dlstdt, dlret, dlstcd) |>
              mutate(month = floor_date(dlstdt, "month")), by = c("permno", "month")) |>
  select(permno, cusip, ncusip, month, ret, retx, vol, shrout, prc, altprc, exchcd, siccd, cfacpr, cfacshr, dlret, dlstcd,
         comnam, ticker, shrcls) |>
  mutate(month = as.Date(month)) |>
  collect() 

# Manipulate
# CRSP mktcap, vol & lag
crsp_monthly <- crsp_monthly |>
  mutate(vol = if_else(vol == -99, NA_real_, vol*100),
         prc = abs(prc),
         altprc = abs(altprc),
         mktcap = shrout * 10^3 * abs(altprc) / 10^6) |>
  mutate(mktcap = if_else(mktcap == 0, NA_real_, mktcap))

mktcap_lag <- crsp_monthly |>
  mutate(month = month %m+% months(1)) |>
  select(permno, month, mktcap_lag = mktcap)

crsp_monthly <- crsp_monthly |>
  left_join(mktcap_lag, by = c("permno", "month"))

rm(mktcap_lag)

# Delisting returns
crsp_monthly <- crsp_monthly |>
  mutate(dlret = case_when(
    #is.na(dlret) & (dlstcd == 500 | (dlstcd >= 520 & dlstcd <= 584)) & (exchcd == 1 | exchcd == 2) ~ -0.35,
    #is.na(dlret) & (dlstcd == 500 | (dlstcd >= 520 & dlstcd <= 584)) & (exchcd == 3) ~ -0.55,
    is.na(dlret) & (dlstcd == 500 | (dlstcd >= 520 & dlstcd <= 584)) ~ -0.30,
    is.na(dlret) ~ 0,
    dlret < -1 ~ -1,
    .default = dlret
  )) |>
  mutate(ret = if_else(is.na(ret) & dlret != 0, 0, ret)) |> 
  mutate(ret_adj = (1 + ret) * (1 + dlret) - 1) |>
  select(-c(dlstcd))

# Excess returns
crsp_monthly <- crsp_monthly |>
  left_join(factors_ff_monthly |> select(month, rf), by = "month") |>
  mutate(
    ret_excess = ret_adj - rf,
    ret_excess = pmax(ret_excess, -1)
  ) |>
  select(-ret_adj, -rf)

# Exchange codes
crsp_monthly <- crsp_monthly |>
  mutate(exchange = case_when(
    exchcd %in% c(1, 31) ~ "NYSE",
    exchcd %in% c(2, 32) ~ "AMEX",
    exchcd %in% c(3, 33) ~ "NASDAQ",
    TRUE ~ "Other"
  ))

# Industry codes
crsp_monthly <- crsp_monthly |>
  mutate(industry = case_when(
    siccd >= 1 & siccd <= 999 ~ "Agriculture",
    siccd >= 1000 & siccd <= 1499 ~ "Mining",
    siccd >= 1500 & siccd <= 1799 ~ "Construction",
    siccd >= 2000 & siccd <= 3999 ~ "Manufacturing",
    siccd >= 4000 & siccd <= 4899 ~ "Transportation",
    siccd >= 4900 & siccd <= 4999 ~ "Utilities",
    siccd >= 5000 & siccd <= 5199 ~ "Wholesale",
    siccd >= 5200 & siccd <= 5999 ~ "Retail",
    siccd >= 6000 & siccd <= 6999 ~ "Finance",
    siccd >= 7000 & siccd <= 8999 ~ "Services",
    siccd >= 9000 & siccd <= 9999 ~ "Public",
    TRUE ~ "Missing"
  ))

# Drop NAs
crsp_monthly <- crsp_monthly |>
  drop_na(ret_excess, mktcap, mktcap_lag)

# Check for duplicates
crsp_monthly |>
  distinct(permno, month) |> 
  nrow() == nrow(crsp_monthly |> drop_na(permno)) # Check if distinct observations = starting number

# Save 
crsp_monthly |>
  dbWriteTable(conn = data_crsp_comparison, 
               name = "crsp_monthly_old", 
               value = _,
               overwrite = TRUE)

crsp_monthly_old <- crsp_monthly
rm(crsp_monthly)

# CRSP Index
crsp_monthly_indices_old <- msi_db |>
  collect() |>
  select(date, vwretd, vwretx, ewretd, ewretx) |>
  mutate(month = floor_date(date, "month")) |>
  select(-date)

# Save 
crsp_monthly_indices_old |>
  dbWriteTable(conn = data_crsp_comparison, 
               name = "crsp_monthly_indices_old", 
               value = _,
               overwrite = TRUE)


# CRSP daily old ----------------------------------------------------------
# Connection
dsf_db <- tbl(wrds, in_schema("crsp", "dsf"))

## Stock market indices 
dsi_db <- tbl(wrds, in_schema("crsp", "dsi"))

# Partition into batches

permnos <- tbl(wrds, in_schema("crsp", "dsf")) |>
  select(permno) |>
  distinct(permno) |>
  pull()

batch_size <- 500
batches <- ceiling(length(permnos) / batch_size)

# Download data
for (j in 1:batches) {
  
  permno_batch <- permnos[
    ((j - 1) * batch_size + 1):min(j * batch_size, length(permnos))
  ]
  
  crsp_daily_sub <- dsf_db |>
    filter(permno %in% permno_batch) |>
    select(permno, date, prc, vol, ret, retx, shrout) |>
    collect()
  
  if (j == 1) {
    crsp_daily_old <- crsp_daily_sub
  }
  
  if (j > 1) {
    crsp_daily_old <- crsp_daily_old |>
      rbind(crsp_daily_sub)
  }
  
  rm(crsp_daily_sub)
  cat("Batch", j, "out of", batches, "done\n")
}

crsp_daily_old <- crsp_daily_old |>
  mutate(vol = ifelse(vol == -99, NA_real_, vol),
         prc = abs(prc)) 

# CRSP Data with share and exchange codes 
crsp_daily_old <- crsp_daily_old |>
  mutate(month = floor_date(date, "month")) |> 
  left_join(crsp_monthly_old |> select(permno, month, exchcd),
            by = c("permno", "month")) |> 
  select(-month)

# Save
crsp_daily_old |>
  dbWriteTable(conn = data_crsp_comparison, 
               name = "crsp_daily_old", 
               value = _,
               overwrite = TRUE)

# Load daily CRSP indices 
crsp_daily_indices_old <- dsi_db |>
  collect() |>
  select(date, vwretd, vwretx, ewretd, ewretx) 

# Save 
crsp_daily_indices_old |>
  dbWriteTable(conn = data_crsp_comparison, 
               name = "crsp_daily_indices_old", 
               value = _,
               overwrite = TRUE)

rm(crsp_daily_old, crsp_monthly_old,
   crsp_daily_indices_old, crsp_monthly_indices_old,
   dsf_db, dsi_db, msedelist_db, msenames_db, msf_db, msi_db,
   permnos, permno_batch)


# CRSP Monthly NEW -------------------------------------------------
# Load
## Returns
msf_db <- tbl(wrds, in_schema("crsp", "msf_v2"))

## Identifying information
stksecurityinfohist_db <- tbl(wrds, in_schema("crsp", "stksecurityinfohist"))

## Delisting information 
stkdelists_db <- tbl(wrds, in_schema("crsp", "stkdelists"))

## Stock market indices 
si_db <- tbl(wrds, in_schema("crsp", "wrds_monthlyindexret_query"))

# CRSP
crsp_monthly <- msf_db |>
  filter(mthcaldt >= start_date & mthcaldt <= end_date) |>
  select(permno, mthcaldt, mthret, mthretx, mthvol, shrout, mthprc) |> 
  inner_join(
    stksecurityinfohist_db |>
      filter(sharetype == "NS" & 
               securitytype == "EQTY" & 
               securitysubtype == "COM" & 
               usincflg == "Y" & 
               issuertype %in% c("ACOR", "CORP")) |> 
      select(permno, secinfostartdt, secinfoenddt, siccd, ticker, primaryexch, conditionaltype, tradingstatusflg, cusip, securitynm, shareclass, sharetype, securitytype, securitysubtype, issuertype, usincflg),
    join_by(permno)
  ) |>
  filter(mthcaldt >= secinfostartdt & mthcaldt <= secinfoenddt) |>
  filter(primaryexch %in% c("N", "A", "Q"),
         conditionaltype == "RW",
         tradingstatusflg == "A") |> 
  mutate(month = floor_date(mthcaldt, "month")) |>
  select(
    permno, # Security identifier
    date = mthcaldt, # Date of the observation
    month, # Month of the observation
    ret = mthret, # Return
    retx = mthretx, # Return
    vol = mthvol,
    shrout, # Shares outstanding (in thousands)
    prc = mthprc, # Last traded price in a month
    primaryexch, # Primary exchange code
    siccd, # Industry code
    cusip,
    ticker,
    securitynm
  ) |>
  collect() |>
  mutate(
    month = ymd(month),
    shrout = shrout * 1000
  )

# Manipulate
# CRSP mktcap & lag
crsp_monthly <- crsp_monthly |>
  mutate(mktcap = shrout * prc / 10^6,
         mktcap = na_if(mktcap, 0))

mktcap_lag <- crsp_monthly |>
  mutate(month = month %m+% months(1)) |>
  select(permno, month, mktcap_lag = mktcap)

crsp_monthly <- crsp_monthly |>
  left_join(mktcap_lag, join_by(permno, month))

rm(mktcap_lag)

# Excess returns
crsp_monthly <- crsp_monthly |>
  left_join(factors_ff_monthly |> select(month, rf), by = "month") |>
  mutate(
    ret_excess = ret - rf,
    ret_excess = pmax(ret_excess, -1)
  ) |>
  select(-ret, -rf)

# Exchange codes
crsp_monthly <- crsp_monthly |>
  mutate(exchange = case_when(
    primaryexch == "N" ~ "NYSE",
    primaryexch == "A" ~ "AMEX",
    primaryexch == "Q" ~ "NASDAQ",
    .default = "Other"
  ))

# Industry codes
crsp_monthly <- crsp_monthly |>
  mutate(industry = case_when(
    siccd >= 1 & siccd <= 999 ~ "Agriculture",
    siccd >= 1000 & siccd <= 1499 ~ "Mining",
    siccd >= 1500 & siccd <= 1799 ~ "Construction",
    siccd >= 2000 & siccd <= 3999 ~ "Manufacturing",
    siccd >= 4000 & siccd <= 4899 ~ "Transportation",
    siccd >= 4900 & siccd <= 4999 ~ "Utilities",
    siccd >= 5000 & siccd <= 5199 ~ "Wholesale",
    siccd >= 5200 & siccd <= 5999 ~ "Retail",
    siccd >= 6000 & siccd <= 6799 ~ "Finance",
    siccd >= 7000 & siccd <= 8999 ~ "Services",
    siccd >= 9000 & siccd <= 9999 ~ "Public",
    .default = "Missing"
  ))

# Drop NAs
crsp_monthly <- crsp_monthly |>
  drop_na(ret_excess, mktcap, mktcap_lag)

# Check for duplicates
crsp_monthly |>
  distinct(permno, month) |> 
  nrow() == nrow(crsp_monthly |> drop_na(permno)) # Check if distinct observations = starting number

# Save 
crsp_monthly |>
  dbWriteTable(conn = data_crsp_comparison, 
               name = "crsp_monthly_new", 
               value = _,
               overwrite = TRUE)

crsp_monthly_new <- crsp_monthly
rm(crsp_monthly)

# Load new CRSP indices 
crsp_monthly_indices_new <- si_db |>
  collect() |>
  select(mthcaldt, vwretd, vwretx, ewretd, ewretx) |>
  mutate(month = floor_date(mthcaldt, "month")) |>
  select(-mthcaldt)

# Save 
crsp_monthly_indices_new |>
  dbWriteTable(conn = data_crsp_comparison, 
               name = "crsp_monthly_indices_new", 
               value = _,
               overwrite = TRUE)


# CRSP Daily new data ----------------------------------------------------------------------------------------
# Connection
dsf_db <- tbl(wrds, in_schema("crsp", "dsf_v2")) 

## Stock market indices 
di_db <- tbl(wrds, in_schema("crsp", "wrds_dailyindexret_query"))

# Partition into batches
permnos <- tbl(wrds, in_schema("crsp", "dsf_v2")) |>
  select(permno) |>
  distinct(permno) |>
  pull()

batch_size <- 500
batches <- ceiling(length(permnos) / batch_size)

# Download data
for (j in 1:batches) {
  
  permno_batch <- permnos[
    ((j - 1) * batch_size + 1):min(j * batch_size, length(permnos))
  ]
  
  crsp_daily_sub <- dsf_db |>
    filter(permno %in% permno_batch) |>
    select(permno, dlycaldt, dlyprc, dlyvol, dlyret, dlyretx, shrout) |>
    collect()
  
  if (j == 1) {
    crsp_daily_new <- crsp_daily_sub
  }
  
  if (j > 1) {
    crsp_daily_new <- crsp_daily_new |>
      rbind(crsp_daily_sub)
  }
  
  rm(crsp_daily_sub)
  cat("Batch", j, "out of", batches, "done\n")
}

crsp_daily_new <- crsp_daily_new |>
  rename(date = dlycaldt, 
         shrout = shrout) |>
  mutate(dlyvol = ifelse(dlyvol == -99, NA_real_, dlyvol),
         dlyprc = abs(dlyprc)) 

# CRSP Data with share and exchange codes 
crsp_daily_new <- crsp_daily_new |>
  mutate(month = floor_date(date, "month")) |> 
  left_join(crsp_monthly_new |> select(permno, month, exchange),
            by = c("permno", "month")) |> 
  select(-month)

# Save 
crsp_daily_new |>
  dbWriteTable(conn = data_crsp_comparison, 
               name = "crsp_daily_new", 
               value = _,
               overwrite = TRUE)

# Load new CRSP indices 
crsp_daily_indices_new <- di_db |>
  collect() |>
  select(dlycaldt, vwretd, vwretx, ewretd, ewretx) |>
  rename(date = dlycaldt)


# Save 
crsp_daily_indices_new |>
  dbWriteTable(conn = data_crsp_comparison, 
               name = "crsp_daily_indices_new", 
               value = _,
               overwrite = TRUE)

rm(crsp_daily_new, crsp_monthly_new,
   crsp_daily_indices_new, crsp_monthly_indices_new,
   di_db, dsf_db, msf_db, si_db, stkdelists_db, stksecurityinfohist_db,
   permnos, permno_batch)


# CRSP Compustat link ----------------------------------------------------------
# Load linking table
ccmxpf_linktable <- tbl(wrds, in_schema("crsp", "ccmxpf_linktable")) |>
  collect()

# Manipulate
ccmxpf_linktable <- ccmxpf_linktable |>
  filter(linktype %in% c("LU", "LC") &
           linkprim %in% c("P", "C") &
           usedflag == 1) |>
  select(permno = lpermno, gvkey, linkdt, linkenddt) |>
  mutate(linkenddt = replace_na(linkenddt, Sys.Date()))

# Save 
ccmxpf_linktable |>
  dbWriteTable(conn = data_crsp_comparison, 
               name = "ccmxpf_linktable", 
               value = _,
               overwrite = TRUE)


# Delisting and distribution info -----------------------------------------
msf_db <- tbl(wrds, in_schema("crsp", "msf_v2"))

# Assess delisting and distributions
delisting_distributions <- msf_db |> 
  filter(mthcaldt >= start_date & mthcaldt <= end_date) |>
  select(permno, mthcaldt, mthdelflg, mthdiscnt) |> 
  collect() |> 
  mutate(month = floor_date(mthcaldt, "month"),
         delisting = if_else(mthdelflg == "N", FALSE, TRUE), # There are A, G, M, N, P, and V - N is no delisting
         distribution = mthdiscnt != 0) |>
  select(permno, month, delisting, distribution)
  
# Save
delisting_distributions |>
  dbWriteTable(conn = data_crsp_comparison, 
               name = "delisting_distributions", 
               value = _,
               overwrite = TRUE) 


# Disconnect --------------------------------------------------------------
dbDisconnect(data_crsp_comparison)
dbDisconnect(wrds)
