# 06_robustness.R
# Robustness checks: re-runs the estimation and evaluation with one setting changed
# at a time, saves the results in two tables (accuracy and pairwise differences) and
# prints an overview.

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(here)
})

CHECKS <- list(
  hvz_per_share = list(estimate = TRUE, settings = list(INCLUDE_HVZ_PS = TRUE)), # HVZ per share
  raw_inputs = list(estimate = TRUE, settings = list(APPLY_TO_RAW = TRUE)), # raw year-t inputs
  price_deflator = list(estimate = FALSE, settings = list(PS_DEFLATOR = "price")), # Li and Mohanram (2014, p. 1158)
  no_winsorizing = list(estimate = FALSE, settings = list(WINS_P = 0)), # errors not winsorized
  period_75_08 = list(estimate = FALSE, settings = list(EVAL_T_MAX = 2008)), # Li and Mohanram (2014, p. 1161)
  period_09_25 = list(estimate = FALSE, settings = list(EVAL_T_MIN = 2009)) # after their sample
)

run_check <- function(name, check) {
  clean <- file.path(tempdir(), name) # forecasts and errors: temporary folder
  tables <- here("output/tables/robustness", name)
  dir.create(clean, showWarnings = FALSE, recursive = TRUE)
  dir.create(tables, showWarnings = FALSE, recursive = TRUE)
  cfg <- c(check$settings, list(CLEAN_DIR = clean, TABLE_DIR = tables, VERBOSE = FALSE))

  if (check$estimate) {
    env <- new.env(parent = globalenv()); list2env(cfg, env)
    sys.source(here("R/03_estimate.R"), envir = env)
  } else {
    file.copy(here("data/clean/forecasts.parquet"), # estimation unchanged: baseline forecasts
              file.path(clean, "forecasts.parquet"), overwrite = TRUE)
  }
  env <- new.env(parent = globalenv()); list2env(cfg, env)
  sys.source(here("R/04_evaluate.R"), envir = env)
  message("check done: ", name)
}

for (nm in names(CHECKS)) run_check(nm, CHECKS[[nm]])

# Collect
read_check <- function(file) {
  base <- read.csv(here("output/tables", file)) %>% mutate(check = "baseline")
  rest <- lapply(names(CHECKS), function(nm)
    read.csv(here("output/tables/robustness", nm, file)) %>% mutate(check = nm))
  bind_rows(c(list(base), rest)) %>% relocate(check)
}

acc <- read_check("eval_bias_accuracy.csv") %>%
  select(check, h, model, years, avg_n, acc_mean, acc_med, bias_mean, t_bias)
pw <- read_check("eval_pairwise.csv") %>%
  select(check, h, comparison, d_acc_mean, t_acc_mean, d_acc_med, t_acc_med,
         d_bias_mean, t_bias_mean)

write.csv(acc, here("output/tables/robustness_accuracy.csv"), row.names = FALSE)
write.csv(pw, here("output/tables/robustness_pairwise.csv"), row.names = FALSE)

# Overview
# Mean absolute error per model and t-statistics of the differences (H2, H3)
check_order <- c("baseline", names(CHECKS))
wide_acc <- reshape(acc[, c("check", "h", "model", "acc_mean")],
                    idvar = c("check", "h"), timevar = "model", direction = "wide")
names(wide_acc) <- sub("acc_mean.", "MAE_", names(wide_acc))
key <- c("EP - HVZ", "RI - HVZ", "HVZ - RW", "EP - RW", "RI - RW")
wide_t <- reshape(pw[pw$comparison %in% key, c("check", "h", "comparison", "t_acc_mean")],
                  idvar = c("check", "h"), timevar = "comparison", direction = "wide")
names(wide_t) <- sub("t_acc_mean.", "t: ", names(wide_t))
overview <- merge(wide_acc, wide_t, by = c("check", "h"))
overview <- overview[order(match(overview$check, check_order), overview$h), ]
overview[-(1:2)] <- lapply(overview[-(1:2)], round, 3)

print(overview[overview$h %in% c(1, 3, 5), ], row.names = FALSE)

hp <- pw[pw$check == "hvz_per_share" & grepl("HVZps", pw$comparison), ]
message("\nHVZ per share vs. other models (negative t: first more accurate):")
print(hp %>% mutate(across(where(is.double), ~ round(.x, 4))) %>%
        select(h, comparison, d_acc_mean, t_acc_mean, d_bias_mean, t_bias_mean),
      row.names = FALSE)
