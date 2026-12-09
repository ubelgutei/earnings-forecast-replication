# 03_estimate.R
# Estimates the HVZ, EP and RI models by pooled OLS on rolling 10-year windows and
# applies the coefficients to each firm's year-t data to forecast earnings one to
# five years ahead. Adds the random walk forecast and summarizes the coefficients.
# HVZ (dollars): E(t+s) = a0 + a1 A + a2 D + a3 DD + a4 E + a5 NegE + a6 AC
# EP (per share): EPS(t+s) = b0 + b1 NegE + b2 EPS + b3 NegE*EPS
# RI (per share): EPS(t+s) = v0 + v1 NegE + v2 EPS + v3 NegE*EPS + v4 BPS + v5 TACC
# RW: E(t+s) = E(t)

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(here)
})

# Settings
# setting() takes the value set by 06_robustness.R if there is one, else the default
setting <- function(name, default) get0(name, envir = parent.frame(), ifnotfound = default)

CLEAN_DIR <- setting("CLEAN_DIR", here("data/clean"))
TABLE_DIR <- setting("TABLE_DIR", here("output/tables"))
VERBOSE <- setting("VERBOSE", TRUE)
INCLUDE_HVZ_PS <- setting("INCLUDE_HVZ_PS", FALSE) # robustness: HVZ per share

T_START <- 1975 # first forecast year; book equity is rarely reported before
T_END <- 2025 # last forecast year with CRSP June data
WINDOW <- 10 # years per regression, Li and Mohanram (2014, p. 1158)
H <- 1:5
MIN_OBS <- 500 # skip a regression with fewer observations
NW_LAG <- 9 # consecutive 10-year windows share 9 years
APPLY_TO_RAW <- setting("APPLY_TO_RAW", FALSE) # winsorized inputs, Li and Mohanram (2014, p. 1157)

MODELS <- list(
  HVZ = list(y = "E_lead%d_w", flag = "has_hvz",
             x = c("at_w", "dvc_w", "DD", "E_w", "NegE", "AC_w")),
  EP = list(y = "EPS_lead%d_w", flag = "has_ep",
            x = c("NegE", "EPS_w", "NegE_EPS_w")),
  RI = list(y = "EPS_lead%d_w", flag = "has_ri",
            x = c("NegE", "EPS_w", "NegE_EPS_w", "BPS_w", "TACC_ps_w"))
)
if (INCLUDE_HVZ_PS) { # HVZ on the per-share scale of EP and RI, Li and Mohanram (2014, p. 1155)
  MODELS$HVZps <- list(y = "EPS_lead%d_w", flag = "has_hvz",
                       x = c("at_ps_w", "dvc_ps_w", "DD", "EPS_w", "NegE", "AC_ps_w"))
}

# Helpers
ts_t <- function(x) mean(x) / (sd(x) / sqrt(length(x))) # Li and Mohanram (2014, p. 1160)

nw_t <- function(x, L = NW_LAG) { # Newey-West t-statistic with Bartlett weights
  n <- length(x); e <- x - mean(x)
  v <- sum(e^2) / n
  for (l in seq_len(min(L, n - 1))) {
    v <- v + 2 * (1 - l / (L + 1)) * sum(e[(l + 1):n] * e[1:(n - l)]) / n
  }
  mean(x) / sqrt(v / n)
}

# Data
panel <- read_parquet(here("data/clean/panel.parquet")) %>% as.data.frame()
panel$NegE_EPS <- panel$NegE * panel$EPS # raw interaction term

apply_names <- function(x) if (APPLY_TO_RAW) sub("_w$", "", x) else x # raw inputs: drop "_w"

fc <- panel %>% # one row per firm and forecast year
  filter(t >= T_START, t <= T_END) %>%
  select(gvkey, t) %>%
  as.data.frame()

coef_rows <- list()

# Rolling estimation
for (t0 in T_START:T_END) {
  for (s in H) {
    for (m in names(MODELS)) {
      spec <- MODELS[[m]]
      y_var <- sprintf(spec$y, s)

      dt_train <- panel %>% # forecast years t0-s-9 to t0-s
        filter(t >= t0 - s - WINDOW + 1, t <= t0 - s, .data[[spec$flag]]) %>%
        select(all_of(c(y_var, spec$x))) %>%
        filter(if_all(everything(), ~ !is.na(.x)))
      if (nrow(dt_train) < MIN_OBS) next

      fitLM <- lm(reformulate(spec$x, response = y_var), data = dt_train)

      coef_rows[[length(coef_rows) + 1]] <- data.frame(
        model = m,
        h = s,
        t = t0,
        term = sub("(Intercept)", "Intercept", names(coef(fitLM)), fixed = TRUE),
        estimate = unname(coef(fitLM)),
        n = nobs(fitLM),
        adj_r2 = summary(fitLM)$adj.r.squared)

      x_ap <- apply_names(spec$x)
      dt_now <- panel %>% # year-t data of each firm
        filter(t == t0, .data[[spec$flag]]) %>%
        select(gvkey, all_of(x_ap)) %>%
        filter(if_all(everything(), ~ !is.na(.x)))
      yhat <- predict(fitLM, newdata = setNames(dt_now[x_ap], spec$x))

      col <- paste0("f_", m, "_", s)
      if (!col %in% names(fc)) fc[[col]] <- NA_real_
      idx <- which(fc$t == t0)
      fc[[col]][idx[match(dt_now$gvkey, fc$gvkey[idx])]] <- yhat
    }
  }
  if (VERBOSE) message("forecast year ", t0, " done")
}

rw <- panel %>% # random walk, Li and Mohanram (2014, p. 1156)
  filter(t >= T_START, t <= T_END) %>%
  transmute(gvkey, t, f_RW = E, f_RWps = EPS) # dollars (vs HVZ) and per share (vs EP, RI)
fc <- fc %>% left_join(rw, by = c("gvkey", "t"))

f_cols <- grep("^f_", names(fc), value = TRUE)
fc <- fc[rowSums(!is.na(fc[f_cols])) > 0, ] # firm-years with at least one forecast
fc <- fc[, c("gvkey", "t", sort(f_cols))]

# Coefficient summary
coefs <- bind_rows(coef_rows)

summary_tab <- coefs %>%
  group_by(model, h, term) %>%
  summarise(mean_coef = mean(estimate),
            t_ts = ts_t(estimate),
            t_nw = nw_t(estimate),
            mean_adj_r2 = mean(adj_r2),
            mean_n = round(mean(n)),
            n_years = n(),
            first_t = min(t), last_t = max(t),
            .groups = "drop") %>%
  mutate(model = factor(model, levels = names(MODELS)),
         term = factor(term, levels = unique(c("Intercept",
                                               unlist(lapply(MODELS, `[[`, "x")))))) %>%
  arrange(model, h, term) %>%
  mutate(model = as.character(model), term = as.character(term))

# Save
dir.create(CLEAN_DIR, showWarnings = FALSE, recursive = TRUE)
dir.create(TABLE_DIR, showWarnings = FALSE, recursive = TRUE)
write_parquet(fc, file.path(CLEAN_DIR, "forecasts.parquet"))
write.csv(coefs, file.path(TABLE_DIR, "coefficients_by_year.csv"), row.names = FALSE)
write.csv(summary_tab, file.path(TABLE_DIR, "coefficients_summary.csv"), row.names = FALSE)

# Print
if (VERBOSE) { # h = 1 to 3, compare with Li and Mohanram (2014, p. 1160)
  show <- summary_tab %>%
    filter(h <= 3) %>%
    mutate(across(c(mean_coef, t_ts, t_nw), ~ round(.x, 4)),
           mean_adj_r2 = round(100 * mean_adj_r2, 1))
  print(as.data.frame(show), row.names = FALSE)
  message("\nForecast file: ", nrow(fc), " firm-years, ", length(f_cols), " forecast columns")
  message("Non-missing forecasts per column:")
  print(colSums(!is.na(fc[sort(f_cols)])))
}
