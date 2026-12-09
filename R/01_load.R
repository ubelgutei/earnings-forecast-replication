# 01_load.R
# Opens every raw data file once and prints its structure: the variable list,
# Compustat annual fundamentals, the CRSP monthly stock file, the CRSP-Compustat
# link table and the Fama-French industries. Nothing is saved.

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(readxl)
  library(here)
})

# Settings
# setting() takes the value set before running the script if there is one, else the default
setting <- function(name, default) get0(name, envir = parent.frame(), ifnotfound = default)

RAW_DIR <- setting("RAW_DIR", here("data/raw")) # folder with the raw data files

# Helpers
to_date <- function(x) as.Date(x, tz = "UTC") # dates are stored as UTC midnight

# 1. Variable descriptions
vars <- read_excel(file.path(RAW_DIR, "variable_description.xlsx"))
glimpse(vars)

# 2. Compustat annual fundamentals
funda <- read_parquet(file.path(RAW_DIR, "exc_funda.parquet")) %>% # gvkey-fyear, $ millions
  mutate(across(c(datadate, date_sur), to_date))
glimpse(funda)

funda %>%
  summarise(firm_years = n(),
            firms = n_distinct(gvkey),
            first_fyear = min(fyear, na.rm = TRUE),
            last_fyear = max(fyear, na.rm = TRUE)) %>%
  as.data.frame()

# 3. CRSP monthly stock file
msf <- open_dataset(file.path(RAW_DIR, "exc_msf_v2.parquet")) # large: reads the structure only
msf$schema

msf %>%
  summarise(security_months = n(),
            securities = n_distinct(permno)) %>%
  collect() %>%
  as.data.frame()

# 4. CRSP-Compustat link table
link <- read_parquet(file.path(RAW_DIR, "mergetable.parquet")) %>% # gvkey to permno, per month
  mutate(date_sur = to_date(date_sur))
glimpse(link)

# 5. Fama-French industries
ffind <- read_parquet(file.path(RAW_DIR, "ffind.parquet"))
glimpse(ffind)
