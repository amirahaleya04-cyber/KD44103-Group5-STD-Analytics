# KD44103-Group5-STD-Analytics

An end-to-end big data pipeline for analysing sexually transmitted diseases (STDs) in Malaysia.
KD44103 Big Data Analytics, Group 5, Topic A (Public Health Analytics).

The pipeline ingests Ministry of Health STD data (HIV, AIDS, syphilis, gonorrhoea, chancroid) by
state for 2017–2024. It joins the data to DOSM population estimates and stores everything in SQLite.
It then cleans the data and recomputes incidence, explores each disease, compares forecasting
models in R and Spark MLlib, benchmarks R against Spark, and clusters states on their combined disease
profile.

```
 data.gov.my CSV ─┐                                     ┌─> EDA per disease (05, 06, 08)
 data.gov.my API ─┼─> SQLite data/std.db ─> std_clean ──┼─> forecasting: naive / ETS / Spark LR (03)
 (JSON)           │    (01, 01b)            (02, 07)    ├─> k-means clustering of states (09)
 DOSM CSV ────────┘                                     └─> R vs Spark benchmark (04)
```

## Data

| Dataset | Source | Type | File |
|---|---|---|---|
| STD cases and incidence by state | MOH via [data.gov.my](https://data.gov.my/data-catalogue/std_state) | Structured CSV | `data/raw/std_state.csv` (640 rows) |
| The same dataset via the Open API | `api.data.gov.my/data-catalogue?id=std_state` | Semi-structured JSON | saved to `data/raw/api/` |
| Population by state, sex, age and ethnicity | [OpenDOSM population_state](https://open.dosm.gov.my/data-catalogue/population_state) | Structured CSV | `data/raw/population_state.csv` (270,063 rows) |

Notes on the data:
- The raw STD data spells syphilis as **`syphillis`**. `02_clean_std.R` renames it to `syphilis`.
- MOH reports W.P. Putrajaya under W.P. Kuala Lumpur, so the population data is merged the same way.
- DOSM population is in thousands. Incidence = cases ÷ population × 100,000.
- The licence for all data is CC BY 4.0.

## Requirements

- R ≥ 4.2 with RStudio.
- These packages, installed once:
  ```r
  install.packages(c("DBI", "RSQLite", "dplyr", "tidyr", "readr", "ggplot2", "scales",
                     "jsonlite", "httr2", "forecast", "tidyverse", "skimr", "broom",
                     "cluster", "ggrepel", "sparklyr"))
  ```
- For the Spark steps (03 and 04) only:
  - Java 8, 11 or 17.
  - A local Spark install, done once with `sparklyr::spark_install()`.

## How to run

1. Clone the repository and open `kd44103.Rproj` in RStudio. The working directory must be the project root.
2. Run the scripts **in this order**:

| Step | Script | Owner | What it does | Output |
|---|---|---|---|---|
| 1 | `R/01_build_db.R` | Amirah | Loads both CSVs into SQLite and builds `population_clean` | `data/std.db` |
| 1b | `01b_ingest_api.R` | Thenershini | Ingests std_state from the JSON API and checks it against the CSV row for row | `raw_std_api` and `api_metadata` tables; `data/processed/api_csv_validation.csv` |
| 2 | `R/02_clean_std.R` | Amirah / Thenershini | Joins population, recomputes incidence, and builds the state and national tables | `std_clean` and `std_national` tables |
| 3 | `R/03_run_forecast.R` | Amirah | Defines `run_forecast(disease, sc)`: naive, ETS and Spark MLlib linear regression on a 2023–24 holdout | used by 05 and 08 |
| 4 | `R/04_benchmark.R` | Amirah | Defines `run_benchmark(sc)`: R vs Spark aggregation at 1×, 5× and 10× data size | `data/processed/benchmark_results.csv` |
| 5 | `R/05_aids_plots.R` | Thenershini | AIDS EDA and forecast plots | `dashboard/plots/thenershini_aids_*` |
| 6 | `R/06_gono_chancroid.R` | Izzati | Gonorrhoea and chancroid EDA, regression models and plots | `dashboard/plots/izzati_*` |
| 7 | `R/07_population_check.R` | Delia | Joins to population in SQL and checks the recomputed incidence against the published values | `data/processed/delia_incidence_*`, `dashboard/plots/delia_incidence_*` |
| 8 | `R/08_syphilis.R` | Delia | Syphilis checks, 6 EDA plots, quasi-Poisson trend model and projection, holdout forecast | `dashboard/plots/delia_syphilis_*` |
| 9 | `R/09_run_kmeans.R` | Delia | `run_kmeans()`: chooses k by elbow and silhouette, then clusters all diseases jointly | `dashboard/plots/delia_cluster_*` |

From the RStudio Console:
```r
source("R/01_build_db.R")
source("01b_ingest_api.R")            # needs internet
source("R/02_clean_std.R")            # if the file only defines clean_std(), also run:
                                      #   con <- DBI::dbConnect(RSQLite::SQLite(), "data/std.db"); clean_std(con); DBI::dbDisconnect(con)

# Spark steps (optional; scripts 05 and 08 fall back to local R if Spark is not open)
source("R/03_run_forecast.R"); source("R/04_benchmark.R")
sc <- sparklyr::spark_connect(master = "local")
run_benchmark(sc)

source("R/05_aids_plots.R")
source("R/06_gono_chancroid.R")
source("R/07_population_check.R")
source("R/08_syphilis.R")
source("R/09_run_kmeans.R")
sparklyr::spark_disconnect(sc)
```

You can also run each step on its own from a terminal, for example `Rscript R/09_run_kmeans.R`.

## Repository structure

```
├── R/                  # pipeline scripts, numbered in run order
│   └── theme_std.R     # shared ggplot theme and one colour per disease
├── 01b_ingest_api.R    # JSON API ingestion
├── data/
│   ├── raw/            # source CSVs (committed) and API responses
│   ├── processed/      # result tables (CSV)
│   └── std.db          # SQLite database (not committed; rebuilt by step 1)
├── dashboard/plots/    # every figure as .png (report) and .rds (dashboard)
├── notebooks/          # exploratory notebooks
└── report/             # technical report
```

Each member's outputs use their name as a prefix (`amirah_`, `thenershini_`, `izzati_`,
`delia_`), so different people's scripts never overwrite each other's files.

## Team

| Member | Responsibilities |
|---|---|
| Amirah | Database build, data cleaning, HIV pipeline, forecasting function (Spark MLlib), R vs Spark benchmark, dashboard |
| Thenershini | AIDS pipeline, JSON API ingestion and validation, `clean_std()` refactor |
| Izzati | Gonorrhoea and chancroid pipeline, shared plot theme |
| Delia | Syphilis pipeline, population join and incidence verification, `run_kmeans()` joint clustering, GitHub and README |

## Git workflow

- `main` should only change through pull requests.
- Each member works on their own branch, for example `feature/syphilis`. They push the branch and open a pull request, and one teammate reviews it before it's merged.
- Before opening a pull request, pull the latest `main` and check your script still runs.

## AI usage

Every AI-assisted section is labelled in the code, for example `# AI-assisted (Claude), date`, as the assignment requires.
The technical report includes an AI usage declaration.
