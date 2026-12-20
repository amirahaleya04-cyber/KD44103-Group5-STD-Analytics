# KD44103 – Group 5: STD Analytics in Malaysia

An end-to-end Big Data Analytics project analysing sexually transmitted diseases (STDs) in Malaysia from **2017 to 2024** using R, SQLite and Apache Spark.

**Course:** KD44103 – Big Data Analytics  
**Group:** 5  
**Project Topic:** Topic A – Public Health Analytics: Public Health Analytics

---

## 1. Project Overview

This project analyses five sexually transmitted diseases in Malaysia:

- HIV
- AIDS
- Syphilis
- Gonorrhoea
- Chancroid

The project combines government health data, population data and Malaysian news headlines. The data is stored and processed through an SQLite database before being used for statistical analysis, forecasting, clustering and text mining.

The project includes:

- Data ingestion from CSV files and the data.gov.my Open API.
- Data auditing, cleaning and validation.
- Population integration and recalculation of incidence rates.
- National and state-level exploratory data analysis (EDA).
- Cross-disease analysis and trend comparisons.
- Forecasting, model evaluation and projections for 2025–2027.
- K-means clustering across all diseases and separately by disease.
- News text mining using word frequency and TF-IDF.
- Runtime benchmarking between R and Apache Spark.
- An interactive HTML dashboard built with Flexdashboard.

**Technologies:** R, RStudio, SQLite, Apache Spark, `sparklyr`, `tidyverse`, `tidytext`, `ggplot2` and Flexdashboard.

## 2. Data Sources

| Dataset | Source | Format / Location |
|---|---|---|
| STD cases and incidence by state | [Ministry of Health – data.gov.my](https://data.gov.my/data-catalogue/std_state) | CSV: `data/raw/std_state.csv` |
| STD data through the Open API | [data.gov.my API](https://api.data.gov.my/) | JSON: `data/raw/api/` |
| Population by state, sex, age and ethnicity | [Department of Statistics Malaysia – OpenDOSM](https://open.dosm.gov.my/data-catalogue/population_state) | CSV: `data/raw/population_state.csv` |
| Malaysian STD-related news headlines | News sources collected for this project | CSV: `data/raw/news_headlines.csv` |

The analysis focuses on the period **2017–2024**. News headlines are used for text mining and analysis of disease-related media coverage.

### Data preparation

The preprocessing scripts perform checks and transformations including:

- Recoding the raw disease label `syphillis` to `syphilis`.
- Removing Malaysia national-total rows from the state-level dataset to avoid double counting; national totals are calculated separately.
- Aligning the Putrajaya population records with the MOH state naming convention.
- Converting DOSM population values from thousands to persons.
- Joining STD records with population data.
- Recalculating incidence per 100,000 population.

The incidence formula is:

\[
\text{Incidence rate} = \frac{\text{Number of cases}}{\text{Population}} \times 100,000
\]

Zero-case records are retained as valid observations.

## 3. Project Workflow

```text
Government STD CSV ─────────┐
data.gov.my Open API (JSON) ├──> Data ingestion
DOSM population CSV ────────┤
News headlines CSV ────────┘
                              |
                              v
                    SQLite database
                       data/std.db
                              |
                              v
                 Data cleaning and validation
                   R/02_preprocess.R
                              |
                              v
             Cleaned state and national STD tables
                  + cleaned news headlines
                              |
             ┌────────────────┼─────────────────┐
             v                v                 v
        EDA and insights   Forecasting      News text mining
             |             and model             |
             |             evaluation            |
             v                v                 v
       State analysis    Projections        Word frequency
       and clustering    to 2025–2027        and TF-IDF
             └────────────────┼─────────────────┘
                              |
                              v
                     Final HTML dashboard
                  dashboard/dashboard.Rmd
```

## 4. Repository Structure

```text
KD44103-Group5-STD-Analytics/
│
├── 01b_ingest_api.R
├── kd44103.Rproj
├── README.md
│
├── R/
│   ├── 01_build_db.R
│   ├── 02_preprocess.R
│   ├── 03_run_forecast.R
│   ├── 03b_amirah_plots.R
│   ├── 04_benchmark.R
│   ├── 05_aids_plots.R
│   ├── 06_gono_chancroid.R
│   ├── 07_population_check.R
│   ├── 08_syphilis.R
│   ├── 09_run_kmeans.R
│   ├── 10_text_mining.R
│   ├── 11_news_sql.R
│   ├── 12_insights.R
│   ├── 13_projections.R
│   ├── 14_model_performance.R
│   ├── 15_disease_clustering.R
│   ├── 16_overview_analysis.R
│   ├── 17_dashboard_data.R
│   ├── 18_dashboard_charts.R
│   ├── theme_std.R
│   └── theme_dashboard.R
│
├── data/
│   ├── raw/
│   │   ├── std_state.csv
│   │   ├── population_state.csv
│   │   ├── news_headlines.csv
│   │   └── api/
│   │       └── [downloaded API JSON files]
│   │
│   └── processed/
│       └── [generated analysis and model result CSV files]
│
├── dashboard/
│   ├── dashboard.Rmd
│   ├── dashboard.html
│   └── plots/
│       └── [generated PNG and RDS plots]
│
└── data/std.db
    [created locally when the database script is run]
```

`data/std.db`, processed result files and generated plots are produced by running the project scripts. The exact files available in these folders may change as the analysis is updated.

## 5. Software Requirements

### Required software

- R version 4.2 or later.
- RStudio.
- SQLite (used through the R packages `DBI` and `RSQLite`).
- Internet access when retrieving the latest data from the data.gov.my API.
- Java and Apache Spark for the Spark-based forecasting and benchmarking tasks.

### R packages

Install the main packages in the RStudio Console:

```r
install.packages(c(
  "DBI",
  "RSQLite",
  "tidyverse",
  "lubridate",
  "scales",
  "jsonlite",
  "httr2",
  "skimr",
  "broom",
  "forecast",
  "glmnet",
  "xgboost",
  "cluster",
  "ggrepel",
  "tidytext",
  "wordcloud",
  "sparklyr",
  "flexdashboard",
  "rmarkdown",
  "knitr"
))
```

Some scripts use additional packages through `tidyverse`. Install any package reported as missing by R before running the relevant script.

### Apache Spark setup

Install a local Spark version through `sparklyr`:

```r
sparklyr::spark_install()
```

Spark is used for the Spark MLlib forecasting workflow and the R-versus-Spark benchmark. The scripts that use Spark require a working local Spark installation and Java environment.

## 6. How to Run the Project

### Step 1: Clone and open the project

Clone this repository, then open `kd44103.Rproj` in RStudio.

Run all commands from the **project root directory**. This is important because the scripts use relative file paths such as `data/raw/` and `dashboard/plots/`.

### Step 2: Build the database and prepare the data

Run the following scripts in the RStudio Console:

```r
# Create the SQLite database and import the raw CSV datasets
source("R/01_build_db.R")

# Retrieve STD data from the data.gov.my Open API and compare it with the CSV
# Requires an internet connection
source("01b_ingest_api.R")

# Clean and validate the STD data; create state and national tables
source("R/02_preprocess.R")

# Import and clean the news headlines into SQLite
source("R/11_news_sql.R")
```

The database is created at `data/std.db`. It contains the imported datasets and the tables created by the cleaning and news workflows.

If you are not rerunning the API ingestion, you can skip `01b_ingest_api.R` and use the supplied raw CSV dataset.

### Step 3: Run the analysis scripts

Run the analysis scripts after the database and cleaned tables have been created.

```r
# Population and incidence validation
source("R/07_population_check.R")

# Forecasting function and benchmark function
source("R/03_run_forecast.R")
source("R/04_benchmark.R")

# Disease-specific analysis
source("R/05_aids_plots.R")
source("R/06_gono_chancroid.R")
source("R/08_syphilis.R")
source("R/03b_amirah_plots.R")

# Cross-disease insights and projections
source("R/12_insights.R")
source("R/13_projections.R")
source("R/14_model_performance.R")

# State clustering
source("R/09_run_kmeans.R")
source("R/15_disease_clustering.R")

# National and state-level overview
source("R/16_overview_analysis.R")

# News text mining
source("R/10_text_mining.R")
```

**Spark note:** `R/03_run_forecast.R` defines the forecasting function. The Spark-based forecasting and benchmark steps require a Spark connection. The relevant analysis scripts should be run according to their own comments and requirements. Some disease analysis scripts can use a local equivalent when no Spark connection is open.

For scripts that require Spark, create a connection with:

```r
sc <- sparklyr::spark_connect(master = "local")

# Run the Spark-dependent forecasting or benchmark commands here.

sparklyr::spark_disconnect(sc)
```

### Step 4: Generate the final dashboard

After the required analysis scripts have generated their result files, open:

```text
dashboard/dashboard.Rmd
```

The dashboard loads its data and chart functions from:

- `R/17_dashboard_data.R`
- `R/18_dashboard_charts.R`

In RStudio, click **Knit** to generate the HTML dashboard. The output is:

```text
dashboard/dashboard.html
```

The dashboard brings together the project's overview, statistical and predictive analysis, news analysis and conclusions.

## 7. Main Analysis Components

| Component | Script(s) | Purpose |
|---|---|---|
| Database creation | `R/01_build_db.R` | Imports STD and population CSV data into SQLite. |
| API ingestion | `01b_ingest_api.R` | Retrieves STD data in JSON format, stores the response and validates it against the CSV dataset. |
| Data preprocessing | `R/02_preprocess.R` | Audits, cleans and validates STD data; joins population and creates cleaned state and national tables. |
| Population validation | `R/07_population_check.R` | Checks population data and compares recalculated incidence with published MOH incidence. |
| Forecasting | `R/03_run_forecast.R`, `R/13_projections.R`, `R/14_model_performance.R` | Runs forecasting models, evaluates model performance and produces projections. |
| Disease analysis | `R/03b_amirah_plots.R`, `R/05_aids_plots.R`, `R/06_gono_chancroid.R`, `R/08_syphilis.R` | Examines disease-specific trends and patterns. |
| Benchmarking | `R/04_benchmark.R` | Compares processing time between R and Spark. |
| Clustering | `R/09_run_kmeans.R`, `R/15_disease_clustering.R` | Groups states using combined disease profiles and disease-specific profiles. |
| Cross-disease insights | `R/12_insights.R` | Examines relationships and patterns across diseases. |
| Overview analysis | `R/16_overview_analysis.R` | Produces national and state-level summary statistics. |
| News database | `R/11_news_sql.R` | Cleans news headlines and stores them in SQLite. |
| Text mining | `R/10_text_mining.R` | Analyses news text using word frequency and TF-IDF. |
| Dashboard data and charts | `R/17_dashboard_data.R`, `R/18_dashboard_charts.R` | Prepares dashboard data and creates its visualisations. |

## 8. Visualisation and Dashboard

The project uses two shared theme files:

- `R/theme_std.R` provides consistent disease colours and formatting for analysis plots.
- `R/theme_dashboard.R` provides the colour palette and chart styling used by the final dashboard.

Generated plots are saved in `dashboard/plots/` in PNG and RDS formats where applicable. CSV outputs from analysis scripts are saved in `data/processed/`.

The final dashboard is built with Flexdashboard and presents the group's results in one HTML report.

## 9. Team Responsibilities

| Member | Main responsibilities |
|---|---|
| **Amirah** | Project leadership, database setup, data cleaning, HIV analysis, forecasting, projections, cross-disease insights and R-versus-Spark benchmarking. |
| **Thenershini** | AIDS analysis, data.gov.my API ingestion and validation, and data preprocessing contributions. |
| **Izzati** | Gonorrhoea and chancroid analysis, news data preparation and text mining, shared plotting themes, and dashboard development. |
| **Delia** | Syphilis analysis, population integration and incidence validation, and K-means clustering. |

## 10. GitHub Collaboration

GitHub is used for version control and collaboration.

Recommended workflow:

1. Pull the latest changes before starting work.
2. Create or switch to a branch for the task.
3. Make and test changes locally.
4. Commit and push the changes.
5. Create a pull request for review.
6. Merge the changes into the integrated branch after review.

Example branch names:

```text
feature/hiv-analysis
feature/aids-analysis
feature/gonorrhoea-chancroid
feature/syphilis-analysis
feature/text-mining
feature/dashboard
```

## 11. AI Usage Declaration

AI tools were used to assist with selected parts of the project, including code development, debugging and documentation. AI-assisted sections are identified in the relevant scripts using comments, in accordance with the assignment requirements. An AI usage declaration is also included in the project report.

## 12. Project Outcomes

The project provides an integrated workflow for analysing STD patterns in Malaysia from 2017 to 2024. Its outputs include:

- Integrated structured CSV, semi-structured JSON and unstructured news text.
- Centralised data storage using SQLite.
- Cleaned STD data with population-based incidence calculations.
- National and state-level descriptive analysis.
- Disease trend analysis and cross-disease insights.
- Forecast evaluation and projections for 2025–2027.
- State clustering using K-means.
- News text mining using word frequency and TF-IDF.
- R-versus-Spark processing benchmark results.
- A consolidated HTML dashboard.

---

**Project:** KD44103 Big Data Analytics – Group 5  
**Topic:** Public Health Analytics – Sexually Transmitted Diseases in Malaysia
