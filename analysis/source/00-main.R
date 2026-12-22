
# Main R Script for running the analysis and generating the results for the project

# Set a seed for reproducibility
set.seed(1902)


# library-load -----------------------------------------------------------

### run the following line on code only the first time you are running the project 
### to install the packages used in the project
renv::restore() # Optional

library(here)
pkgload::load_all(here()) # load project functions in R/

safe_source_all <- function(dir, exclude = character()) {
  scripts <- list.files(
    path       = dir,
    pattern    = "\\.[Rr]$",
    full.names = TRUE
  )
  # 00-main.R lives in analysis/source and would otherwise source itself
  scripts <- scripts[!basename(scripts) %in% c("00-main.R", exclude)]
  invisible(lapply(scripts, source))
}

# source-scripts ---------------------------------------------------------
# we exclude the rebuild_data logic because it makes the analytical pipeline
# not reproducible. that is because the team relies on external APIs
# that are constantly changing, which makes the data and as a consequence,
# the analytical pipelines unstable.

# # the cleaned data already ships in data/, so rebuilding it from the raw
# # inputs (which are not tracked by Git) is optional; set to FALSE to skip

# # ACLED's terms of use do not allow redistributing its data, so users must
# # download it themselves (see README); without it, the ACLED steps are skipped
# has_acled_input <- dir.exists(here("data-raw", "input", "acled"))

# data-raw ---------------------------------------------------------------
# uncomment below if you want to rebuild the data from the raw inputs (data-raw/input)
# rebuild_data <- dir.exists(here("data-raw", "input"))

# if (rebuild_data) {
#   if (!has_acled_input) {
#     message("ACLED raw data not found in data-raw/input/acled: skipping acled.R.")
#   }

#   safe_source_all(
#     here("data-raw", "source"),
#     exclude = if (!has_acled_input) "acled.R"
#   )
# }

# analysis ---------------------------------------------------------------
# checked only after data-raw/source runs, since acled.R creates these files
has_acled_data <- all(
  file.exists(here("data-raw", "output", c("acled.csv", "acled_regional.csv")))
)

if (!has_acled_data) {
  message("ACLED data not found in data-raw/output: skipping 03-demonstration.R (Figures 5a, 5b and 6).")
}

safe_source_all(
  here("analysis", "source"),
  exclude = if (!has_acled_data) "03-demonstration.R"
)
