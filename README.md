# earnings-replication

R code for the bachelor's thesis "Cross-Sectional Earnings Forecasts: Replication and
Evaluation of Accounting-Based Forecasting Models" (University of Cologne). It replicates
the HVZ, EP and RI earnings forecasting models of Li and Mohanram (2014) and compares
them with a random walk.

## R packages

Tested with R 4.5.2. Install the packages once:

```r
install.packages(c("arrow", "dplyr", "here", "readxl"))
```

`readxl` is only needed for the optional `R/01_load.R`.

## Input files

The chair's Compustat and CRSP extract is licensed and not part of this repository.
Keep the files in one folder under these exact names:

| File | Content | Needed by |
|---|---|---|
| `exc_funda.parquet` | Compustat annual fundamentals | `run.R` |
| `exc_msf_v2.parquet` | CRSP monthly stock file | `run.R` |
| `mergetable.parquet` | CRSP-Compustat link table | `run.R` |
| `ffind.parquet` | Fama-French industries | `R/01_load.R` only |
| `variable_description.xlsx` | variable list | `R/01_load.R` only |

## Run

Open a terminal in this folder and give the data folder as the only argument:

```
Rscript --vanilla run.R "D:/sciebo/thesis-data"
```

`run.R` checks the packages and the input files, then runs `R/02_build_sample.R` to
`R/06_robustness.R` in order. The full run takes about 5 minutes. If `Rscript` is not
found, use its full path, for example `"C:/Program Files/R/R-4.5.2/bin/Rscript.exe"`.
A message from arrow that the `tzdb` package is not installed can be ignored.

To run single scripts instead, for example line by line in RStudio, set the working
directory to this folder, define `RAW_DIR <- "D:/sciebo/thesis-data"` and run the scripts
in order. `R/01_load.R` only prints the structure of the raw files; each later script
reads the files written by the one before.

## Results

All results are saved as CSV files in `output/tables/`:

| File | Content |
|---|---|
| `sample_selection.csv`, `sample_by_year.csv` | sample construction |
| `desc_variables.csv`, `desc_forecasts.csv` | descriptive statistics |
| `coefficients_summary.csv`, `coefficients_by_year.csv` | regression coefficients |
| `eval_bias_accuracy.csv`, `eval_annual.csv` | forecast bias and accuracy |
| `eval_pairwise.csv`, `eval_h1_h4.csv` | model comparisons and hypothesis tests |
| `eval_size.csv` | small versus large firms |
| `robustness_accuracy.csv`, `robustness_pairwise.csv` | robustness checks |

Each robustness check also has its own folder in `output/tables/robustness/`. The
intermediate panel, forecasts and forecast errors are saved as parquet files in
`data/clean/`.
