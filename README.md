# KD44103 – Group 5: STD Analytics in Malaysia

An end-to-end Big Data Analytics pipeline for analysing sexually transmitted diseases (STDs) in Malaysia.

**Course:** KD44103 – Big Data Analytics
**Group:** 5
**Project Topic:** Topic A – Public Health Analytics

## 1. Project Overview

This project develops an end-to-end data analytics pipeline to examine sexually transmitted diseases (STDs) in Malaysia from 2017 to 2024.

The analysis covers five diseases: HIV, AIDS, syphilis, gonorrhoea and chancroid. Data is collected from the Ministry of Health (MOH) through data.gov.my and supplemented with population estimates from the Department of Statistics Malaysia (DOSM).

The pipeline integrates structured, semi-structured and unstructured data, stores the datasets in an SQLite database, and prepares them for analysis. It then performs data cleaning, incidence calculation, exploratory data analysis (EDA), forecasting, performance benchmarking, state-level clustering and text mining.

R is used for data processing and visualisation, SQLite for data storage, and Apache Spark through `sparklyr` for distributed processing and machine learning. A shared plotting theme ensures consistent visualisations, while a final dashboard combines the group's analytical outputs.

### Project Workflow

```text
MOH STD Data (CSV) ──────┐
MOH Open API (JSON) ─────┼──> SQLite Database
DOSM Population (CSV) ───┘          │
                                   ▼
                             Data Cleaning
                                   │
                              std_clean
                                   │
             ┌─────────────────────┼──────────────────────┐
             ▼                     ▼                      ▼
       Disease EDA             Forecasting          K-Means Clustering
       (R / ggplot2)        (Naive / ETS / Spark LR)   (State Profiles)
             │                     │                      │
             └─────────────────────┼──────────────────────┘
                                   ▼
                           R vs Spark Benchmark
                                   │
                                   ▼
                         Shared Plotting Theme
                                   │
                                   ▼
                         Final Interactive Dashboard
```

## 2. Datasets and Data Sources

| Dataset                                     | Source                                                                      | Data Type            | File / Location                                    |
| ------------------------------------------- | --------------------------------------------------------------------------- | -------------------- | -------------------------------------------------- |
| STD cases and incidence by state            | [MOH – data.gov.my](https://data.gov.my/data-catalogue/std_state)           | Structured CSV       | `data/raw/std_state.csv`                           |
| STD data through the Open API               | [data.gov.my API](https://api.data.gov.my/)                                 | Semi-structured JSON | `data/raw/api/`                                    |
| Population by state, sex, age and ethnicity | [DOSM – OpenDOSM](https://open.dosm.gov.my/data-catalogue/population_state) | Structured CSV       | `data/raw/population_state.csv`                    |
| Malaysian STD-related news                  | News sources collected for the project                                      | Unstructured text    | Stored in the project's news data and SQL workflow |

### Dataset Information

- The raw STD dataset contains 640 rows covering five diseases across Malaysian states from 2017 to 2024.
- The population dataset contains 270,063 rows.
- The API provides STD data in JSON format for ingestion and validation against the CSV source.
- News text is used for text mining and analysis of disease-related media coverage.
- The government datasets are licensed under Creative Commons Attribution 4.0 (CC BY 4.0).

### Data Preparation Notes

1. The raw STD dataset uses the spelling `syphillis`. The cleaning script renames this column to `syphilis`.
2. MOH reports W\.P. Putrajaya under W\.P. Kuala Lumpur. The population data is adjusted to use the same state grouping before merging.
3. DOSM population values are provided in thousands. They are converted into actual population figures before incidence is calculated.
4. Incidence is recomputed using:

[
\text{Incidence Rate} =
\frac{\text{Number of Cases}}{\text{Population}}
\times 100,000
]

## 3. System Requirements

### Software Requirements

- R version 4.2 or later
- RStudio
- SQLite
- Java 8, 11 or 17 (required for Spark)
- Apache Spark (required for Spark-related scripts)

### Required R Packages

```r
install.packages(c(
  "DBI", "RSQLite", "dplyr", "tidyr", "readr",
  "ggplot2", "scales", "jsonlite", "httr2",
  "forecast", "tidyverse", "skimr", "broom",
  "cluster", "ggrepel", "sparklyr",
  "flexdashboard", "rmarkdown"
))
```

### Spark Setup

Install a local Spark version once using:

```r
sparklyr::spark_install()
```

Spark is required for the Spark forecasting and benchmarking components. Other data processing and exploratory analysis can be performed without Spark, where supported by the individual scripts.

## 4. How to Run the Project

### Step 1: Clone the Repository

Clone the GitHub repository and open `kd44103.Rproj` using RStudio.

Ensure that the working directory is set to the project root directory.

### Step 2: Execute the Scripts

Run the scripts in the following order to maintain the correct data dependencies and ensure that all visualisations are ready before generating the dashboard.

| Step | Script                    | Responsible Member   | Description                                                                                                               | Main Output                                             |
| ---- | ------------------------- | -------------------- | ------------------------------------------------------------------------------------------------------------------------- | ------------------------------------------------------- |
| 1    | `R/01_build_db.R`         | Amirah               | Imports the MOH and DOSM CSV datasets into SQLite and prepares the population table.                                      | `data/std.db`                                           |
| 2    | `01b_ingest_api.R`        | Thenershini          | Retrieves STD data from the JSON API and validates it against the CSV dataset.                                            | `raw_std_api`, `api_metadata`, `api_csv_validation.csv` |
| 3    | `R/02_preprocess.R`        | Amirah / Thenershini | Cleans STD data, joins population estimates, recomputes incidence and prepares state-level and national-level tables.     | `std_clean`, `std_national`                             |
| 4    | `R/03_run_forecast.R`     | Amirah               | Defines `run_forecast()` to compare naive, ETS and Spark MLlib linear regression models using a 2023–2024 holdout period. | Forecast results                                        |
| 5    | `R/04_benchmark.R`        | Amirah               | Defines `run_benchmark()` to compare R and Spark processing performance at different data sizes.                          | `benchmark_results.csv`                                 |
| 6    | `R/05_aids_plots.R`       | Thenershini          | Performs AIDS exploratory analysis and generates visualisations.                                                          | `dashboard/plots/thenershini_aids_*`                    |
| 7    | `R/06_gono_chancroid.R`   | Izzati               | Analyses gonorrhoea and chancroid trends, performs regression analysis and generates visualisations.                      | `dashboard/plots/izzati_*`                              |
| 8    | `R/07_population_check.R` | Delia                | Validates recomputed disease incidence against published MOH incidence values.                                            | `delia_incidence_*`                                     |
| 9    | `R/08_syphilis.R`         | Delia                | Performs syphilis analysis, generates EDA plots, fits a quasi-Poisson trend model and produces forecast results.          | `dashboard/plots/delia_syphilis_*`                      |
| 10   | `R/09_run_kmeans.R`       | Delia                | Defines and runs `run_kmeans()` to determine suitable clusters and group states based on combined disease profiles.       | `dashboard/plots/delia_cluster_*`                       |
| 11   | `R/theme_std.R`           | Izzati               | Defines the shared ggplot theme and consistent colour palettes for diseases and forecasting models.                       | Shared visualisation theme                              |
| 12   | `dashboard/dashboard.Rmd` | Izzati               | Combines the generated plots and analytical takeaways from all members into one dashboard.                                | Final HTML dashboard                                    |

### Step 3: Run the Pipeline from RStudio

Execute the following commands in the RStudio Console.

**A. Database creation and data ingestion**

```r
source("R/01_build_db.R")

source("01b_ingest_api.R")  # Requires internet access

source("R/02_preprocess.R")
```

If the cleaning script only defines the `clean_std()` function, execute it using:

```r
con <- DBI::dbConnect(
  RSQLite::SQLite(),
  "data/std.db"
)

clean_std(con)

DBI::dbDisconnect(con)
```

**B. Forecasting and benchmarking**

```r
source("R/03_run_forecast.R")
source("R/04_benchmark.R")

sc <- sparklyr::spark_connect(master = "local")

run_benchmark(sc)
```

**C. Disease analysis and clustering**

```r
source("R/05_aids_plots.R")
source("R/06_gono_chancroid.R")
source("R/07_population_check.R")
source("R/08_syphilis.R")
source("R/09_run_kmeans.R")
```

**D. Load the shared plotting theme**

After the theme script has been created, load it into the R environment:

```r
source("R/theme_std.R")
```

The shared theme provides consistent formatting and colour palettes across the group's visualisations. It includes disease colours and forecasting model colours, helping to maintain a consistent appearance throughout the report and dashboard.

**E. Generate the final dashboard**

After all members have generated and saved their plots, open the dashboard R Markdown file in RStudio:

```text
dashboard/dashboard.Rmd
```

Click **Knit** and select the HTML output option, or run:

```r
rmarkdown::render(
  "dashboard/dashboard.Rmd",
  output_format = "html_document"
)
```

The dashboard uses the saved plot outputs from the group members and presents the findings in one consolidated report.

**F. Disconnect Spark**

After completing the Spark-related tasks:

```r
sparklyr::spark_disconnect(sc)
```

Individual scripts can also be executed from a terminal using `Rscript`. For example:

```bash
Rscript R/09_run_kmeans.R
```

## 5. Repository Structure

```text
KD44103-Group5-STD-Analytics/
│
├── R/
│   ├── 01_build_db.R
│   ├── 02_preprocess.R
│   ├── 03_run_forecast.R
│   ├── 04_benchmark.R
│   ├── 05_aids_plots.R
│   ├── 06_gono_chancroid.R
│   ├── 07_population_check.R
│   ├── 08_syphilis.R
│   ├── 09_run_kmeans.R
│   └── theme_std.R
│
├── 01b_ingest_api.R
│
├── data/
│   ├── raw/
│   │   ├── std_state.csv
│   │   ├── population_state.csv
│   │   └── api/
│   │
│   ├── processed/
│   │
│   └── std.db
│
├── dashboard/
│   ├── dashboard.Rmd
│   └── plots/
│
├── notebooks/
│
├── report/
│
└── kd44103.Rproj
```

### Output Management

Each group member saves their generated outputs using an individual name prefix:

- `amirah_`
- `thenershini_`
- `izzati_`
- `delia_`

Visualisation outputs are saved in PNG format for the technical report and RDS format for reuse in the dashboard, where applicable.

The shared `theme_std.R` script provides consistent formatting and colour schemes across the group's plots. The final `dashboard.Rmd` file brings the generated visualisations and analytical takeaways together into a single HTML dashboard.

## 6. Team Responsibilities

| Member          | Responsibilities                                                                                                                                                               |
| --------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------ |
| **Amirah**      |Project leader, HIV analysis, database setup, data cleaning, forecasting and R vs Spark benchmarking.                                   |
| **Thenershini** | AIDS analysis, JSON API ingestion and validation, and clean_std() function.                                    |
| **Izzati**      | Gonorrhoea and chancroid analysis, news text mining, shared plotting theme and final dashboard development.                                   |
| **Delia**       | Syphilis analysis, population integration, incidence validation, K-means clustering and GitHub management.                                    |

## 7. GitHub Collaboration Workflow

GitHub is used to support collaboration, version control and integration of the group's work.

1. The `main` branch contains the integrated project.
2. Each member develops their assigned components in a separate feature branch.
3. Members commit and push their changes to their respective branches.
4. A pull request is created when the work is ready to be integrated.
5. Another team member reviews the changes before they are merged into `main`.
6. Before creating a pull request, members should pull the latest changes from `main` and check that their scripts still work with the updated project.

Example branch names:

```text
feature/hiv-forecast
feature/aids-analysis
feature/gonorrhoea-chancroid
feature/syphilis-clustering
feature/dashboard-theme
```

This workflow helps prevent conflicting changes and keeps the project organised throughout development.

## 8. AI Usage Declaration

AI tools were used to assist with selected parts of the project, including code development, debugging and documentation.

All AI-assisted sections are identified in the relevant scripts using comments that indicate the tool and date of assistance, in accordance with the assignment requirements.

An AI usage declaration is also included in the technical report.

## 9. Project Outcomes

The project aims to provide an integrated analytical workflow for examining STD patterns in Malaysia from 2017 to 2024.

The main outcomes include:

- Integration of structured CSV, semi-structured JSON and unstructured news text.
- Centralised data storage and processing using SQLite.
- Recalculation and validation of STD incidence rates.
- Disease-specific exploratory analysis and visualisations.
- Comparison of naive, ETS and Spark MLlib forecasting approaches.
- Performance benchmarking between R and Spark.
- K-means clustering to identify similarities in state-level disease profiles.
- A shared plotting theme with consistent disease and forecasting model colours.
- A consolidated HTML dashboard presenting the group's analytical findings.

**Project:** KD44103 Big Data Analytics – Group 5
**Topic:** Public Health Analytics – Sexually Transmitted Diseases in Malaysia
