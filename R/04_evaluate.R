# 04_evaluate.R
# Compares the forecasts with actual earnings on a common sample: bias (actual minus
# forecast, scaled by market value) and accuracy (absolute bias) per model and
# horizon, pairwise model differences (H2, H3), small versus large firms, and the
# H1 and H4 tests against HVZ.
# Li and Mohanram (2014, p. 1158)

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
INCLUDE_HVZ_PS <- setting("INCLUDE_HVZ_PS", FALSE)
EVAL_T_MIN <- setting("EVAL_T_MIN", -Inf) # restrict evaluated forecast years
EVAL_T_MAX <- setting("EVAL_T_MAX", Inf)

H <- 1:5
LAST_T_H <- 2026 # actual earnings are complete for t + h <= 2026
WINS_P <- setting("WINS_P", 0.01) # winsorize errors at 1% / 99% per model, horizon and year; 0 = none
# "mv_per_share": June MV / Compustat shares, same share basis as EPS
# "price": June CRSP price, Li and Mohanram (2014, p. 1158)
PS_DEFLATOR <- setting("PS_DEFLATOR", "mv_per_share")
MODELS <- c("HVZ", "EP", "RI", "RW")
PAIRS <- list(c("EP", "HVZ"), c("RI", "HVZ"), c("RI", "EP"), # first minus second
              c("HVZ", "RW"), c("EP", "RW"), c("RI", "RW"))
if (INCLUDE_HVZ_PS) {
  MODELS <- c("HVZ", "HVZps", "EP", "RI", "RW")
  PAIRS <- c(PAIRS, list(c("EP", "HVZps"), c("RI", "HVZps"), c("HVZps", "RW")))
}
PER_SHARE <- c("EP", "RI", "HVZps")

# Helpers
wins <- function(x, p = WINS_P) {
  q <- quantile(x, c(p, 1 - p), na.rm = TRUE, names = FALSE)
  pmin(pmax(x, q[1]), q[2])
}

nw_t <- function(x, L) { # Newey-West t-statistic, lag = horizon (overlapping errors)
  x <- x[!is.na(x)]; n <- length(x); e <- x - mean(x)
  v <- sum(e^2) / n
  for (l in seq_len(min(L, n - 1))) {
    v <- v + 2 * (1 - l / (L + 1)) * sum(e[(l + 1):n] * e[1:(n - l)]) / n
  }
  mean(x) / sqrt(v / n)
}

stars <- function(t) ifelse(abs(t) >= 2.576, "***",
                     ifelse(abs(t) >= 1.960, "**",
                     ifelse(abs(t) >= 1.645, "*", "")))

# Data
panel <- read_parquet(here("data/clean/panel.parquet")) %>%
  select(gvkey, t, MV, PRC, csho, num_range("E_lead", H), num_range("EPS_lead", H)) %>%
  as.data.frame()
fc <- read_parquet(file.path(CLEAN_DIR, "forecasts.parquet")) %>% as.data.frame()
d <- inner_join(fc, panel, by = c("gvkey", "t"))
d$PS_DEFL <- switch(PS_DEFLATOR,
                    mv_per_share = d$MV / d$csho,
                    price = d$PRC)

# 1. Scaled forecast errors
errors <- bind_rows(lapply(H, function(h) {
  a_d <- d[[paste0("E_lead", h)]] # raw actual, dollars
  a_ps <- d[[paste0("EPS_lead", h)]] # raw actual, per share (year-t shares)
  out <- data.frame(gvkey = d$gvkey, t = d$t, h = h, MV = d$MV)
  for (m in MODELS) {
    f <- if (m == "RW") d$f_RW else d[[paste0("f_", m, "_", h)]]
    out[[m]] <- if (m %in% PER_SHARE) (a_ps - f) / d$PS_DEFL else (a_d - f) / d$MV
  }
  out
})) %>%
  filter(t + h <= LAST_T_H, t >= EVAL_T_MIN, t <= EVAL_T_MAX) %>%
  filter(if_all(all_of(MODELS), ~ !is.na(.x))) %>% # common sample
  group_by(h, t) %>%
  mutate(across(all_of(MODELS), wins),
         large = MV >= median(MV)) %>% # size split, Li and Mohanram (2014, p. 1165)
  ungroup() %>%
  as.data.frame()

# 2. Yearly statistics, averaged over years
yearly_stats <- function(df, by) {
  bind_rows(lapply(MODELS, function(m) {
    df %>%
      group_by(across(all_of(by))) %>%
      summarise(model = m,
                n = n(),
                bias_mean = mean(.data[[m]]),
                bias_med = median(.data[[m]]),
                acc_mean = mean(abs(.data[[m]])),
                acc_med = median(abs(.data[[m]])),
                .groups = "drop")
  }))
}

annual <- yearly_stats(errors, c("h", "t"))
main <- annual %>%
  arrange(t) %>%
  group_by(h, model) %>%
  summarise(years = n(),
            avg_n = round(mean(n)),
            t_bias = nw_t(bias_mean, first(h)), # t-statistics before the means overwrite the series
            t_bias_med = nw_t(bias_med, first(h)),
            bias_mean = mean(bias_mean),
            bias_med = mean(bias_med),
            acc_mean = mean(acc_mean),
            acc_med = mean(acc_med),
            .groups = "drop") %>%
  mutate(model = factor(model, levels = MODELS)) %>%
  arrange(h, model) %>%
  mutate(model = as.character(model))

# 3. Pairwise differences (H2, H3)
pairwise <- function(df, by = character()) {
  bind_rows(lapply(PAIRS, function(p) {
    a <- p[1]; b <- p[2]
    df %>%
      mutate(d_acc = abs(.data[[a]]) - abs(.data[[b]]), # < 0: first model more accurate
             d_bias = .data[[a]] - .data[[b]]) %>%
      group_by(across(all_of(c(by, "h", "t")))) %>%
      summarise(d_acc_mean = mean(d_acc), d_acc_med = median(d_acc),
                d_bias_mean = mean(d_bias), .groups = "drop") %>%
      arrange(t) %>%
      group_by(across(all_of(c(by, "h")))) %>%
      summarise(comparison = paste(a, "-", b),
                t_acc_mean = nw_t(d_acc_mean, first(h)),
                t_acc_med = nw_t(d_acc_med, first(h)),
                t_bias_mean = nw_t(d_bias_mean, first(h)),
                d_acc_mean = mean(d_acc_mean),
                d_acc_med = mean(d_acc_med),
                d_bias_mean = mean(d_bias_mean),
                .groups = "drop")
  })) %>%
    arrange(across(all_of(c(by, "h"))))
}

pw <- pairwise(errors)

# 4. Size split (H4)
size_annual <- yearly_stats(errors %>% mutate(size = ifelse(large, "large", "small")),
                            c("size", "h", "t"))
size_main <- size_annual %>%
  arrange(t) %>%
  group_by(size, h, model) %>%
  summarise(avg_n = round(mean(n)),
            t_bias = nw_t(bias_mean, first(h)),
            bias_mean = mean(bias_mean),
            acc_mean = mean(acc_mean),
            acc_med = mean(acc_med),
            .groups = "drop")
size_pw <- pairwise(errors %>% mutate(size = ifelse(large, "large", "small")), "size")

# 5. H1 and H4 tests against HVZ
test_model <- function(m) {
  annual_gaps <- errors %>%
    mutate(gain = abs(HVZ) - abs(.data[[m]])) %>% # > 0: model m more accurate than HVZ
    group_by(h, t) %>%
    summarise(
      bias_gap = abs(mean(.data[[m]])) - abs(mean(HVZ)), # H1: < 0 = m less biased
      size_gap = mean(gain[!large]) - mean(gain[large]), # H4: > 0 = gain larger for small firms
      .groups = "drop"
    ) %>%
    arrange(h, t)

  annual_gaps %>%
    group_by(h) %>%
    summarise(
      model = .env$m,
      H1_gap = mean(bias_gap), H1_t = nw_t(bias_gap, first(h)),
      H4_gap = mean(size_gap), H4_t = nw_t(size_gap, first(h)),
      .groups = "drop"
    )
}

hypothesis_tests <- bind_rows(test_model("EP"), test_model("RI"))

# 6. Save
dir.create(CLEAN_DIR, showWarnings = FALSE, recursive = TRUE)
dir.create(TABLE_DIR, showWarnings = FALSE, recursive = TRUE)
write_parquet(errors, file.path(CLEAN_DIR, "errors.parquet"))
write.csv(main, file.path(TABLE_DIR, "eval_bias_accuracy.csv"), row.names = FALSE)
write.csv(pw, file.path(TABLE_DIR, "eval_pairwise.csv"), row.names = FALSE)
write.csv(bind_rows(size_main %>% mutate(type = "level"),
                    size_pw %>% mutate(type = "pairwise")),
          file.path(TABLE_DIR, "eval_size.csv"), row.names = FALSE)
write.csv(annual, file.path(TABLE_DIR, "eval_annual.csv"), row.names = FALSE)
write.csv(hypothesis_tests, file.path(TABLE_DIR, "eval_h1_h4.csv"), row.names = FALSE)

# 7. Print
if (VERBOSE) {
  r4 <- function(df) mutate(df, across(where(is.double), ~ round(.x, 4)))
  message("Common sample per horizon (firm-years) and forecast years:")
  print(errors %>% count(h, name = "firm_years") %>%
          left_join(errors %>% group_by(h) %>%
                      summarise(first_t = min(t), last_t = max(t)), by = "h") %>%
          as.data.frame(), row.names = FALSE)
  message("\nBias and accuracy (time-series averages of yearly statistics):")
  print(as.data.frame(r4(main) %>% mutate(sig = stars(t_bias))), row.names = FALSE)
  message("\nPairwise differences (first minus second):")
  print(as.data.frame(r4(pw) %>% mutate(sig_acc = stars(t_acc_mean))), row.names = FALSE)
  message("\nSize split, mean accuracy:")
  print(as.data.frame(r4(size_main) %>% select(size, h, model, acc_mean, bias_mean)),
        row.names = FALSE)
  message("\nH1 and H4 tests against HVZ:")
  print(as.data.frame(r4(hypothesis_tests)), row.names = FALSE)
}
