# run.R
# Reproduces all result tables in one run: checks the R packages and the input
# files, then runs R/02_build_sample.R to R/06_robustness.R in order.
# Usage, from this folder: Rscript --vanilla run.R "path/to/data-folder"

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1) {
  stop('Give the folder with the data files as the only argument, for example\n',
       '  Rscript --vanilla run.R "D:/sciebo/thesis-data"', call. = FALSE)
}
raw_dir <- normalizePath(args[1], winslash = "/", mustWork = FALSE)
if (!dir.exists(raw_dir)) stop("Data folder not found: ", raw_dir, call. = FALSE)

# Work in the folder of run.R, so that here() finds the project root (.here)
file_arg <- sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE))
if (length(file_arg) == 1) setwd(dirname(normalizePath(file_arg)))

# 1. R packages
pkgs <- c("arrow", "dplyr", "here")
missing_pkgs <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pkgs) > 0) {
  stop("Missing R packages, install them with\n  install.packages(c(",
       paste0('"', missing_pkgs, '"', collapse = ", "), "))", call. = FALSE)
}

# 2. Input files and the columns the scripts use
inputs <- list(
  exc_funda.parquet = c("gvkey", "datadate", "fyear", "ib", "spi", "at", "dvc", "csho",
                        "ceq", "act", "che", "lct", "dlc", "txp", "dp", "ivao", "lt",
                        "dltt", "ivst", "pstk"),
  exc_msf_v2.parquet = c("permno", "permco", "date_sur", "mthprc", "mthcap", "sharetype",
                         "securitytype", "securitysubtype", "usincflg", "primaryexch"),
  mergetable.parquet = c("permno", "gvkey", "date_sur")
)
problems <- character()
for (f in names(inputs)) {
  path <- file.path(raw_dir, f)
  if (!file.exists(path)) {
    problems <- c(problems, paste(f, "is missing"))
    next
  }
  absent <- setdiff(inputs[[f]], arrow::open_dataset(path)$schema$names)
  if (length(absent) > 0) {
    problems <- c(problems, paste0(f, " lacks the columns ", paste(absent, collapse = ", ")))
  }
}
if (length(problems) > 0) {
  stop("Problem with the input files in ", raw_dir, ":\n  ",
       paste(problems, collapse = "\n  "), call. = FALSE)
}

# 3. Scripts 02 to 06, each in a fresh environment
scripts <- c("02_build_sample.R", "03_estimate.R", "04_evaluate.R",
             "05_descriptives.R", "06_robustness.R")

message("Project folder: ", here::here())
message("Data folder: ", raw_dir)
message("R ", getRversion(), ", arrow ", packageVersion("arrow"),
        ", dplyr ", packageVersion("dplyr"), ", here ", packageVersion("here"))

started_all <- Sys.time()
for (s in scripts) {
  message("\n==== ", s, " ====")
  started <- Sys.time()
  env <- new.env(parent = globalenv())
  env$RAW_DIR <- raw_dir # read by 02_build_sample.R
  sys.source(here::here("R", s), envir = env)
  message("==== ", s, " done in ",
          round(as.numeric(difftime(Sys.time(), started, units = "mins")), 1), " min ====")
}

message("\nAll scripts done in ",
        round(as.numeric(difftime(Sys.time(), started_all, units = "mins")), 1), " min.",
        "\nResults: ", here::here("output/tables"))
