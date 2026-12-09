# 02_build_sample.R
# Builds the firm-year panel for the HVZ, EP, RI and RW models from Compustat and
# CRSP: earnings and accruals, future earnings E(t+1) to E(t+5), the forecast year t,
# per-share variables, end-of-June market value, winsorizing and the sample-selection
# counts.

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(here)
})

# Settings
# setting() takes the value set by run.R if there is one, else the default
setting <- function(name, default) get0(name, envir = parent.frame(), ifnotfound = default)

RAW_DIR <- setting("RAW_DIR", here("data/raw")) # folder with the raw data files
WINS_P <- 0.01 # winsorize at 1% / 99% per year, Li and Mohanram (2014, p. 1157)
H <- 1:5 # forecast horizons
CRSP_EXCH <- c("N", "A", "Q") # NYSE, NYSE American, Nasdaq

# Helpers
to_date <- function(x) as.Date(x, tz = "UTC") # dates are stored as UTC midnight

wins <- function(x, p = WINS_P) {
  if (all(is.na(x))) return(x)
  q <- quantile(x, c(p, 1 - p), na.rm = TRUE, names = FALSE)
  pmin(pmax(x, q[1]), q[2])
}

steps <- data.frame(step = character(), n_obs = integer(), n_firms = integer())
log_step <- function(df, label) {
  steps[nrow(steps) + 1, ] <<- list(label, nrow(df), n_distinct(df$gvkey))
  message(sprintf("%-60s %9d obs  %6d firms", label, nrow(df), n_distinct(df$gvkey)))
}

# 1. Compustat
fa <- read_parquet(
  file.path(RAW_DIR, "exc_funda.parquet"),
  col_select = c(gvkey, datadate, fyear, ib, spi, at, dvc, csho, ceq,
                 act, che, lct, dlc, txp, dp, ivao, lt, dltt, ivst, pstk)
) %>%
  mutate(datadate = to_date(datadate))
log_step(fa, "Compustat firm-years (raw excerpt)")

fa <- fa %>% # two records in one fiscal year after a year-end change: keep the latest with earnings
  arrange(gvkey, fyear, is.na(ib), desc(datadate)) %>%
  distinct(gvkey, fyear, .keep_all = TRUE)
log_step(fa, "After removing duplicate gvkey-fiscal years")

# 2. Earnings and accruals
fa <- fa %>%
  mutate(
    spi_missing = is.na(spi),
    E = ib - coalesce(spi, 0), # earnings before special items, Li and Mohanram (2014, p. 1181)
    nca_hvz = act - che, # AC inputs, Li and Mohanram (2014, p. 1181)
    ncl_hvz = lct - coalesce(dlc, 0) - coalesce(txp, 0),
    WC = (act - che) - (lct - coalesce(dlc, 0)), # TACC inputs, Li and Mohanram (2014, p. 1182)
    NCO = (at - act - coalesce(ivao, 0)) - (lt - lct - coalesce(dltt, 0)),
    FIN = (coalesce(ivst, 0) + coalesce(ivao, 0)) -
      (coalesce(dltt, 0) + coalesce(dlc, 0) + coalesce(pstk, 0))
  )

prev <- fa %>% # last year's balance sheet, for the changes
  transmute(gvkey, fyear = fyear + 1L,
            nca_hvz_l = nca_hvz, ncl_hvz_l = ncl_hvz,
            WC_l = WC, NCO_l = NCO, FIN_l = FIN)

fa <- fa %>%
  left_join(prev, by = c("gvkey", "fyear")) %>%
  mutate(
    AC = (nca_hvz - nca_hvz_l) - (ncl_hvz - ncl_hvz_l) - dp,
    TACC = (WC - WC_l) + (NCO - NCO_l) + (FIN - FIN_l),
    ac_missing = is.na(AC),
    tacc_missing = is.na(TACC),
    AC = coalesce(AC, 0), # missing set to 0, Li and Mohanram (2014, p. 1158)
    TACC = coalesce(TACC, 0)
  ) %>%
  select(-nca_hvz, -ncl_hvz, -WC, -NCO, -FIN, -ends_with("_l"))

# 3. Future earnings E(t+1) to E(t+5)
lead_src <- fa %>% select(gvkey, fyear, E)
for (s in H) {
  fa <- fa %>%
    left_join(lead_src %>% transmute(gvkey, fyear = fyear - s,
                                     "E_lead{s}" := E),
              by = c("gvkey", "fyear"))
}

# 4. Forecast year t
fa <- fa %>%
  mutate(
    fye_year = as.integer(format(datadate, "%Y")),
    fye_month = as.integer(format(datadate, "%m")),
    t = fye_year + as.integer(fye_month >= 4) # FYE Apr t-1 to Mar t, Li and Mohanram (2014, p. 1158)
  )

fa <- fa %>% # two fiscal years in one window: keep the most recent
  arrange(gvkey, t, desc(datadate)) %>%
  distinct(gvkey, t, .keep_all = TRUE)
log_step(fa, "After assigning forecast years (one obs per gvkey-t)")

fa <- fa %>% filter(!is.na(E))
log_step(fa, "With non-missing earnings (ib)")

# 5. Per-share variables and dummies
fa <- fa %>%
  mutate(
    ps_ok = !is.na(csho) & csho > 0,
    EPS = if_else(ps_ok, E / csho, NA_real_), # shares of year t, Li and Mohanram (2014, p. 1181)
    BPS = if_else(ps_ok, ceq / csho, NA_real_),
    TACC_ps = if_else(ps_ok, TACC / csho, NA_real_),
    at_ps = if_else(ps_ok, at / csho, NA_real_), # HVZ per share, Li and Mohanram (2014, p. 1155)
    dvc_ps = if_else(ps_ok, dvc / csho, NA_real_),
    AC_ps = if_else(ps_ok, AC / csho, NA_real_),
    across(all_of(paste0("E_lead", H)),
           ~ if_else(ps_ok, .x / csho, NA_real_),
           .names = "EPS_lead{sub('E_lead', '', .col)}"),
    NegE = as.integer(E < 0), # loss dummy
    DD = as.integer(coalesce(dvc, 0) > 0), # dividend-payer dummy
    has_hvz = !is.na(at) & !is.na(dvc),
    has_ep = ps_ok,
    has_ri = ps_ok & !is.na(ceq)
  )

# 6. CRSP end-of-June market value and price
msf_june <- open_dataset(file.path(RAW_DIR, "exc_msf_v2.parquet")) %>%
  filter(sharetype == "NS", securitytype == "EQTY", securitysubtype == "COM", # US common stock
         usincflg == "Y", primaryexch %in% CRSP_EXCH) %>%
  select(permno, permco, date_sur, mthprc, mthcap) %>%
  collect() %>%
  mutate(date_sur = to_date(date_sur)) %>%
  filter(format(date_sur, "%m") == "06", !is.na(mthcap), mthcap > 0)

link_june <- read_parquet(file.path(RAW_DIR, "mergetable.parquet"),
                          col_select = c(permno, gvkey, date_sur)) %>%
  mutate(date_sur = to_date(date_sur)) %>%
  filter(format(date_sur, "%m") == "06", !is.na(gvkey))

gvkey_permco <- link_june %>% # link table has only the primary share class: go via permco
  inner_join(msf_june %>% select(permno, permco, date_sur),
             by = c("permno", "date_sur")) %>%
  distinct(gvkey, permco, date_sur)

crsp <- gvkey_permco %>%
  inner_join(msf_june, by = c("permco", "date_sur"),
             relationship = "many-to-many") %>%
  group_by(gvkey, date_sur) %>%
  summarise(MV = sum(mthcap) / 1000, # all share classes, $ millions
            PRC = abs(mthprc[which.max(mthcap)]), # price of the largest class
            n_permno = n(),
            .groups = "drop") %>%
  mutate(t = as.integer(format(date_sur, "%Y"))) %>%
  select(gvkey, t, MV, PRC, n_permno)

fa <- fa %>%
  left_join(crsp, by = c("gvkey", "t")) %>%
  mutate(in_crsp = !is.na(MV) & !is.na(PRC) & PRC > 0)

fa <- fa %>% filter(in_crsp) # listed firms only; future earnings were attached before this filter
log_step(fa, "Matched to CRSP common stock with June market value and price")

# 7. Winsorize each forecast year
w_vars <- c("at", "dvc", "E", "AC", paste0("E_lead", H),
            "EPS", "BPS", "TACC_ps", paste0("EPS_lead", H),
            "at_ps", "dvc_ps", "AC_ps")

fa <- fa %>%
  group_by(t) %>%
  mutate(across(all_of(w_vars), wins, .names = "{.col}_w")) %>% # raw values kept, copies get _w
  ungroup() %>%
  mutate(NegE_EPS_w = NegE * EPS_w)

# 8. Sample-selection counts
log_step(fa %>% filter(has_hvz), "  ... with HVZ inputs (assets, dividends)")
log_step(fa %>% filter(has_ep), "  ... with EP inputs (shares outstanding > 0)")
log_step(fa %>% filter(has_ri), "  ... with RI inputs (also book equity)")
log_step(fa %>% filter(has_hvz, has_ep, has_ri),
         "  ... with inputs for all three models")

by_year <- fa %>%
  group_by(t) %>%
  summarise(n_all = n(),
            n_hvz = sum(has_hvz), n_ep = sum(has_ep), n_ri = sum(has_ri),
            n_all_models = sum(has_hvz & has_ep & has_ri),
            share_ac_missing = round(mean(ac_missing), 3),
            share_tacc_missing = round(mean(tacc_missing), 3),
            .groups = "drop")

# 9. Save
dir.create(here("data/clean"), showWarnings = FALSE, recursive = TRUE)
dir.create(here("output/tables"), showWarnings = FALSE, recursive = TRUE)

panel <- fa %>%
  select(gvkey, fyear, datadate, t, fye_month,
         has_hvz, has_ep, has_ri, in_crsp,
         E, at, dvc, csho, ceq, AC, TACC, EPS, BPS, TACC_ps, at_ps, dvc_ps, AC_ps,
         starts_with("E_lead"), starts_with("EPS_lead"),
         NegE, DD, MV, PRC, n_permno,
         spi_missing, ac_missing, tacc_missing,
         ends_with("_w")) %>%
  arrange(gvkey, t)

write_parquet(panel, here("data/clean/panel.parquet"))
write.csv(steps, here("output/tables/sample_selection.csv"), row.names = FALSE)
write.csv(by_year, here("output/tables/sample_by_year.csv"), row.names = FALSE)
