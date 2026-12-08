# pigoar2026

<!-- badges: start -->
[![R-CMD-check](https://github.com/WB-PIDA-Data-Science-Shop/pigoar2026/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/WB-PIDA-Data-Science-Shop/pigoar2026/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

## Overview

The `pigoar2026` package is designed to streamline the analysis and 
visualization of the Public Institutions Global Observatory (PIGO): Annual Review 2026.
It provides the following key features:

**Data Transformations:** Scripts to clean and reshape raw inputs, 
located in the `data-raw/source` directory.

**Data Analysis:** Functions in the `R` directory and scripts in the 
`analysis/source` directory for generating visualizations and insights.

This `README` guides you through setting up your environment, restoring 
dependencies, and running the full analysis pipeline. An extended version is 
available in the `documentation/` directory.

## Project Structure

```         
├── data-raw/           # Raw data and initial processing scripts.
│   ├── source/         # Scripts for cleaning raw data (code).
│   ├── input/          # Raw data files provided by the WKGPI team (input data, not tracked by Git).
│   └── output/         # Intermediate outputs for analysis (intermediate data).
├── analysis/           # Report-ready figures and scripts.
│   ├── figs/           # Generated plots; final/ holds the figures used in the report (generated outputs).
│   └── source/         # Scripts for analysis and plotting, including 00-main.R (code).
├── R/                  # Custom R functions (code).
├── data/               # Cleaned data ready to be lazy-loaded for analysis (intermediate data).
├── documentation/      # Reproducibility documentation (extended README).
├── man/                # R package manual pages.
├── tests/              # Unit tests.
├── renv/               # R package dependency management.
├── renv.lock           # Exact package versions used in the analysis.
├── README.md           # Overview to run the workflow.
├── pigoar2026.Rproj    # RStudio project file.
├── .github/            # GitHub Actions workflows (R CMD check).
├── .gitignore          # Files ignored by Git.
├── .Rbuildignore       # Files ignored when building the package.
├── .Rprofile           # Project-specific R startup settings.
├── DESCRIPTION         # Package metadata.
├── LICENSE             # Licensing information.
├── LICENSE.md          # License in Markdown format.
└── NAMESPACE           # Package namespace definition.
```

## Requirements

### Software

- **R**: Version 4.6.1 (the version recorded in `renv.lock`)
- **Dependency Management**: `renv` for managing package dependencies
- **Development Tools**: `devtools` and `pkgload` for package loading

### Hardware

- **Memory**: No minimum required, but 16 GB is recommended.
- **Run Time**: ~12 minutes on recommended hardware.

## Data Availability

Raw input files are not tracked in this repository. They are provided by the 
WKGPI team and must be placed in `data-raw/input/`. The cleaned datasets 
derived from them are shipped in `data/`, so the analysis scripts can be run 
without the raw inputs.

**ACLED:** Data from the Armed Conflict Location & Event Data Project (ACLED) 
is not included in this repository, neither as raw input nor as cleaned data, 
in accordance with ACLED's terms of use. Both the raw files in 
`data-raw/input/acled/` and the cleaned CSVs in `data-raw/output/` are 
gitignored. Figures 5a, 5b and 6 (`analysis/source/03-demonstration.R`) 
depend on it. To reproduce them:

1. Register a user account at [acleddata.com](https://acleddata.com) and download:
   - the [number of demonstration events by country-year](https://acleddata.com/aggregated/number-demonstration-events-country-year) file;
   - the [regional aggregated data](https://acleddata.com/aggregated/aggregated-data-(your-region)) files for every region.
2. Save them in `data-raw/input/acled/`. The file names expected by 
   `data-raw/source/acled.R` reflect the versions used in the report 
   (accessed November 2025); update them if you download a newer release.
3. Run `data-raw/source/acled.R`. It writes the cleaned data to 
   `data-raw/output/acled.csv` and `data-raw/output/acled_regional.csv` 
   (~160 MB), which `03-demonstration.R` reads.

Results obtained with a newer ACLED release may differ from the published figures.

**Errata:** `acled.R` only reads regional files dated `2025-11-01`, but the 
Europe & Central Asia file is dated `2025-11-08`. Europe & Central Asia is 
therefore missing from Figures 5a, 5b and 6 in the published report. The code 
is kept as-is so the pipeline reproduces the published figures.

## Installations for Replication

**1. Restore Package Dependencies:**

a. Clone this repository and open the `pigoar2026.Rproj` file in RStudio.  
b. Execute `renv::restore()` in the RStudio console to install the exact 
   package versions in the `renv.lock` file.

**2. Set the Google Cloud Billing ID (only needed to rebuild the raw data):**

The RAIS data (`data-raw/source/rais_mun.R`) is queried from 
[Base dos Dados](https://basedosdados.org) via Google BigQuery, which requires 
a Google Cloud project ID for billing. Create a file named `.Renviron` in the 
project root (it is gitignored) containing:

```
billing_id=your-gcp-project-id
```

Restart R so the variable is loaded, and check it with `Sys.getenv("billing_id")`.

**3. Execute the Full Workflow:**

Open `analysis/source/00-main.R` and run it. This executes the following in order:

a. **Data Transformation:** If `data-raw/input/` exists, the script sources 
   every script in `data-raw/source/` in alphabetical order to rebuild `data/` 
   from the raw inputs provided by the WKGPI team. Otherwise this step is 
   skipped and the cleaned data already in `data/` is used. To skip it even 
   when the inputs are present, set `rebuild_data <- FALSE` in `00-main.R`. 
   `acled.R` is skipped if `data-raw/input/acled/` does not exist; it writes 
   to `data-raw/output/` rather than `data/`.

b. **Data Analysis & Visualization:** The script sources every script in 
   `analysis/source/` in numerical order. `03-demonstration.R` 
   (Figures 5a, 5b and 6) is skipped, with a message, if the ACLED CSVs 
   are not in `data-raw/output/` (see [Data Availability](#data-availability)). 
   Verify that each plot in `analysis/figs/final/` matches the corresponding 
   figure in the PIGO Annual Review 2026.
