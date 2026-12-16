# ============================================================
# 08b_low_canopy_patch_size.R
#
# Production update for the retained scattered-regeneration scenario.
#
# Run after script 08 and before script 09. It retains the existing
# scattered-regeneration changes to Broadleaved and young_low_canopy_ha, but
# restores woodland_patch_size to its same-tetrad baseline value everywhere.
# The scenario is presented to users as "Low-canopy young woodland".
#
# The scenario ID and production filename are retained, so Later scripts
# do not require corresponding structural changes.
# ============================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tibble)
})

options(scipen = 999)

project_dir <- Sys.getenv("WO_DATA_DIR", "model_data")

scenario_dir <- file.path(
  project_dir,
  "dj_data/scenario_inputs/seven_woodland_scenarios"
)

baseline_path <- file.path(scenario_dir, "predictors_baseline.rds")
scattered_path <- file.path(
  scenario_dir,
  "predictors_scattered_regeneration.rds"
)

diagnostic_dir <- file.path(
  project_dir,
  "dj_outputs/scenarios/regenerating_woodland"
)

dir.create(diagnostic_dir, recursive = TRUE, showWarnings = FALSE)

required_files <- c(baseline_path, scattered_path)
missing_files <- required_files[!file.exists(required_files)]
if (length(missing_files) > 0) {
  stop(
    "Required scenario files are missing:\n",
    paste(missing_files, collapse = "\n"),
    "\nRun script 08 before this update."
  )
}

drop_geometry <- function(data) {
  if (inherits(data, "sf")) sf::st_drop_geometry(data) else data
}

baseline <- drop_geometry(readRDS(baseline_path))
scattered <- drop_geometry(readRDS(scattered_path))

required_columns <- c(
  "tetrad_id",
  "woodland_added_km2",
  "woodland_patch_size"
)

for (dataset_name in c("baseline", "scattered")) {
  dataset <- get(dataset_name)
  missing_columns <- setdiff(required_columns, names(dataset))
  if (length(missing_columns) > 0) {
    stop(
      dataset_name,
      " is missing exact columns: ",
      paste(missing_columns, collapse = ", ")
    )
  }
}

if (!identical(
  as.character(baseline$tetrad_id),
  as.character(scattered$tetrad_id)
)) {
  stop("Baseline and scattered-regeneration tetrad rows are not aligned.")
}

baseline_patch_size <- as.numeric(baseline$woodland_patch_size)
old_scenario_patch_size <- as.numeric(scattered$woodland_patch_size)
woodland_added_km2 <- as.numeric(scattered$woodland_added_km2)
eligible <- is.finite(woodland_added_km2) & woodland_added_km2 > 0

if (any(!is.finite(baseline_patch_size))) {
  stop("Baseline woodland_patch_size contains non-finite values.")
}

scattered$woodland_patch_size <- baseline_patch_size

# Retain the production identifiers expected by prediction and preprocessing.
scattered$scenario_id <- "scattered_regeneration"
scattered$scenario_label <- "Low-canopy young woodland"

if (!isTRUE(all.equal(
  scattered$woodland_patch_size[eligible],
  baseline_patch_size[eligible],
  check.attributes = FALSE
))) {
  stop("Eligible woodland_patch_size values do not match baseline.")
}

if (!isTRUE(all.equal(
  scattered$woodland_patch_size[!eligible],
  baseline_patch_size[!eligible],
  check.attributes = FALSE
))) {
  stop("Ineligible tetrads no longer match baseline woodland_patch_size.")
}

if (any(scattered$woodland_patch_size < 0, na.rm = TRUE)) {
  stop("The production update created negative woodland_patch_size values.")
}

diagnostics <- tibble(
  scenario_id = "scattered_regeneration",
  scenario_label = "Low-canopy young woodland",
  total_tetrads = nrow(scattered),
  eligible_tetrads = sum(eligible),
  ineligible_tetrads = sum(!eligible),
  median_baseline_patch_size_eligible = median(
    baseline_patch_size[eligible],
    na.rm = TRUE
  ),
  median_previous_scenario_patch_size_eligible = median(
    old_scenario_patch_size[eligible],
    na.rm = TRUE
  ),
  median_updated_patch_size_eligible = median(
    scattered$woodland_patch_size[eligible],
    na.rm = TRUE
  ),
  q95_updated_patch_size_eligible = quantile(
    scattered$woodland_patch_size[eligible],
    probs = 0.95,
    na.rm = TRUE,
    names = FALSE
  ),
  maximum_updated_patch_size = max(
    scattered$woodland_patch_size,
    na.rm = TRUE
  )
)

# Keep one recoverable copy of the pre-update production scenario.
backup_path <- file.path(
  diagnostic_dir,
  "predictors_scattered_regeneration_before_baseline_patch_restore.rds"
)
if (!file.exists(backup_path)) {
  file.copy(scattered_path, backup_path, overwrite = FALSE)
}

saveRDS(scattered, scattered_path, compress = FALSE)

validation_copy <- readRDS(scattered_path)
if (nrow(validation_copy) != nrow(scattered)) {
  stop("The updated production file failed its row-count check.")
}
if (!identical(
  as.character(validation_copy$tetrad_id),
  as.character(scattered$tetrad_id)
)) {
  stop("The updated production file failed its tetrad-order check.")
}
if (!isTRUE(all.equal(
  validation_copy$woodland_patch_size,
  scattered$woodland_patch_size,
  check.attributes = FALSE
))) {
  stop("The updated production file failed its patch-size check.")
}

write_csv(
  diagnostics,
  file.path(
    diagnostic_dir,
    "regenerating_woodland_production_check.csv"
  )
)

message("Updated production scenario: ", scattered_path)
message("No other scenario input was changed.")
message("Next run script 09, then the app preparation scripts.")
print(diagnostics, width = Inf)
