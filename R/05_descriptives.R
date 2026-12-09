# 05_descriptives.R
# Descriptive statistics of the regression variables and of the forecasts.

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(here)
})

T_START <- 1975
T_END <- 2025
H <- 1:5
MODELS <- c("HVZ", "EP", "RI", "RW")

describe <- function(x) {
  x <- x[!is.na(x)]
  q <- quantile(x, c(0.01, 0.25, 0.5, 0.75, 0.99), names = FALSE)
  c(N = length(x), Mean = mean(x), SD = sd(x),
    P1 = q[1], P25 = q[2], Median = q[3], P75 = q[4], P99 = q[5])
}

describe_table <- function(df, vars, labels) {
  out <- t(sapply(vars, function(v) describe(df[[v]])))
  data.frame(Variable = labels, out, row.names = NULL, check.names = FALSE)
}

wins <- function(x, p = 0.01) {
  q <- quantile(x, c(p, 1 - p), na.rm = TRUE, names = FALSE)
  pmin(pmax(x, q[1]), q[2])
}

# Table: regressors and outcomes
panel <- read_parquet(here("data/clean/panel.parquet")) %>%
  filter(t >= T_START, t <= T_END, has_hvz, has_ep, has_ri) %>% # inputs for all three models
  as.data.frame()

desc_vars <- rbind(
  cbind(Panel = "A: HVZ model, $ million",
        describe_table(panel,
          c("E_lead1_w", "E_w", "at_w", "dvc_w", "DD", "NegE", "AC_w"),
          c("Earnings t+1", "Earnings t", "Total assets", "Dividends",
            "Dividend payer (DD)", "Loss firm (NegE)", "Working-capital accruals (AC)"))),
  cbind(Panel = "B: EP and RI models, $ per share",
        describe_table(panel,
          c("EPS_lead1_w", "EPS_w", "BPS_w", "TACC_ps_w"),
          c("EPS t+1", "EPS t", "Book value per share", "Total accruals per share (TACC)"))),
  cbind(Panel = "C: Market data, end of June",
        describe_table(panel,
          c("MV", "PRC"),
          c("Market value ($ million)", "Share price ($)")))
)

# Table: forecasts and actual earnings by horizon
errors <- read_parquet(here("data/clean/errors.parquet")) %>% # common evaluation sample
  select(gvkey, t, h) %>% as.data.frame()
fc <- read_parquet(here("data/clean/forecasts.parquet")) %>% as.data.frame()
pm <- read_parquet(here("data/clean/panel.parquet")) %>%
  select(gvkey, t, MV, csho, num_range("E_lead", H)) %>% as.data.frame()

base <- errors %>%
  inner_join(fc, by = c("gvkey", "t")) %>%
  inner_join(pm, by = c("gvkey", "t"))

scaled <- bind_rows(lapply(H, function(h) { # all scaled by market value, like the errors
  b <- base[base$h == h, ]
  data.frame(
    t = b$t, h = h,
    Actual = b[[paste0("E_lead", h)]] / b$MV,
    HVZ = b[[paste0("f_HVZ_", h)]] / b$MV,
    EP = b[[paste0("f_EP_", h)]] * b$csho / b$MV,
    RI = b[[paste0("f_RI_", h)]] * b$csho / b$MV,
    RW = b$f_RW / b$MV
  )
})) %>%
  group_by(h, t) %>%
  mutate(across(c(Actual, all_of(MODELS)), wins)) %>%
  ungroup() %>%
  as.data.frame()

desc_fc <- bind_rows(lapply(H, function(h) {
  s <- scaled[scaled$h == h, ]
  cbind(h = h, describe_table(s, c("Actual", MODELS),
                              c("Actual earnings", MODELS)))
}))

# Save
dir.create(here("output/tables"), showWarnings = FALSE, recursive = TRUE)
write.csv(desc_vars, here("output/tables/desc_variables.csv"), row.names = FALSE)
write.csv(desc_fc, here("output/tables/desc_forecasts.csv"), row.names = FALSE)

# Print
r3 <- function(df) { df[] <- lapply(df, function(x) if (is.numeric(x)) round(x, 3) else x); df }
message("Descriptive statistics, regressors and outcomes (", nrow(panel),
        " firm-years, ", T_START, "-", T_END, "):")
print(r3(desc_vars[, -1]), row.names = FALSE)
message("\nScaled forecasts and actual earnings, h = 1 and 5:")
print(r3(desc_fc[desc_fc$h %in% c(1, 5), ]), row.names = FALSE)
