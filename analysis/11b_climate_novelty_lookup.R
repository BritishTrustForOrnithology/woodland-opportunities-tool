# ============================================================
# 11b_climate_novelty_lookup.R
#
# Saves the tetrad-level climate analogue counts used for the climate novelty
# map as a small lookup for the app. The app uses it to report, for each
# custom or strategic area, the share of tetrads whose projected 2061-2080
# March-July climate has no analogue (or fewer than 10) in 2021-2040.
#
# Output: <deployment_folder>/data/lookups/climate_novelty_tetrads.rds
# ============================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
})

project_dir <- Sys.getenv("WO_DATA_DIR", "model_data")
deploy_dir <- Sys.getenv("WO_APP_DIR", getwd())

counts <- read_csv(
  file.path(
    project_dir, "dj_outputs/model_diagnostics",
    "March_July_future_climate_analogues",
    "March_July_climate_analogue_counts_by_tetrad.csv"
  ),
  show_col_types = FALSE
)

lookup <- counts |>
  transmute(
    easting = as.numeric(easting),
    northing = as.numeric(northing),
    analogue_tetrads = as.integer(current_joint_climate_analogue_tetrads)
  )

stopifnot(nrow(lookup) > 60000, !anyNA(lookup$analogue_tetrads))
saveRDS(lookup, file.path(deploy_dir, "data/lookups/climate_novelty_tetrads.rds"))
message("Saved ", nrow(lookup), " tetrads; ",
        round(100 * mean(lookup$analogue_tetrads == 0), 1), "% with no analogue")
