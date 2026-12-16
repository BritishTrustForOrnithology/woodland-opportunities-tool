# ============================================================
# 08_generate_woodland_scenarios.R
#
# Generate predictor data for the baseline and four woodland expansion
# scenarios:
#
#   1. Baseline
#   2. Broadleaved woodland expansion
#   3. Conifer woodland expansion
#   4. Low-canopy (scattered broadleaved regeneration) woodland
#   5. Structurally complex ("ancient-type") broadleaved expansion
#
# IMPORTANT
# - This script creates scenario predictor datasets and diagnostics.
# - It does not fit GAMs or make bird predictions.
# - New conventional woodland is prevented where mean elevation is >600 m
#   or mapped peat/bog is present.
# - "Ancient-type" is an ecological counterfactual: Broadleaved and
#   ancient_wood are increased together. It does not imply formal
#   designation as ancient woodland.
# ============================================================

library(dplyr)
library(purrr)
library(readr)
library(tidyr)

# ------------------------------------------------------------
# 1. User settings
# ------------------------------------------------------------

project_dir <- Sys.getenv("WO_DATA_DIR", "model_data")

# Use the corrected complete predictor surface. In this file temp_21 and
# precip_21 are the March-July 2021-2040 variables, while temp_61 and
# precip_61 are the equivalent March-July 2061-2080 variables.
# TOW is not part of the woodland scenarios.
input_path <- file.path(
  project_dir,
  "dj_data/checked_inputs/March_July_climate_ssp245",
  "2km_res_combined_data_March_July_climate_corrected_complete.rds"
)

if (!file.exists(input_path)) {
  stop(
    "Required input dataset does not exist:\n",
    input_path
  )
}

output_dir <- file.path(
  project_dir,
  "dj_data/scenario_inputs/seven_woodland_scenarios"
)

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

analysis_data_path <- file.path(
  project_dir,
  "dj_models/model_diagnostics/gb/model_data.rds"
)

# Remaining WorldClim gaps outside the 40,811 modelling tetrads are filled
# from the nearest tetrad with a complete four-variable climate record.
climate_infill_warning_distance_m <- 10000
climate_infill_maximum_distance_m <- 50000

# A tetrad is 4 km2 = 400 ha. The original 10% scenario added
# 0.4 km2 = 40 ha to each eligible tetrad.
tetrad_area_km2 <- 4
target_woodland_addition_km2 <- 0.4

# Explicit units. Do not replace these with automatic inference: km2-valued
# tetrad variables also have maxima below 100 and can be mistaken for percent.
# Broadleaved, Conifer and the LCM open-ground classes are stored as hectares
# per 2 km tetrad. Their combined values can approach the 400 ha tetrad area.
landcover_units <- "hectares"
# ancient_wood is an area derived from the woodland raster and is stored in
# hectares, like areahtless5m. Treating it as km2 causes the cap against total
# woodland to reduce existing ancient_wood values in many tetrads.
ancient_wood_units <- "hectares"
low_canopy_units <- "hectares"
patch_size_units <- "hectares"

allowed_units <- c("km2", "hectares", "percent", "proportion")

if (!landcover_units %in% allowed_units ||
    !ancient_wood_units %in% allowed_units ||
    !low_canopy_units %in% allowed_units ||
    !patch_size_units %in% c("km2", "hectares")) {
  stop("One or more unit settings near the top of the script are invalid.")
}

# Constraints on creation of new trees.
maximum_elevation_m <- 600

# A conservative rule: if a tetrad contains any mapped bog/peat, do not add
# conventional woodland anywhere in that tetrad.
exclude_tetrad_if_any_mapped_peat <- TRUE

# With the full 40 ha addition:
#   - normal expansion creates up to 5 patches averaging 8 ha;
#   - scattered regeneration creates up to 100 patches averaging 0.4 ha.
# Where less woodland can be added, the number of patches falls while these
# target patch sizes are retained approximately.
normal_new_patch_size_ha <- 8
scattered_new_patch_size_ha <- 0.4

# Exact land-cover fields that may supply land for woodland creation.
# Heather and heather grassland are included in the scenario's convertible
# land pool. Bog, wetland, urban, coastal, water and rock classes remain
# non-convertible. Reductions are allocated in proportion to the baseline
# area of each convertible class within each tetrad.
convertible_open_ground_columns <- c(
  "Arable",
  "IG",
  "Neut_G",
  "Calc_G",
  "Acid_G",
  "Heather",
  "Heather_grassland"
)

# Exact mapped bog field used for the conservative tetrad exclusion.
peat_column <- "Bog"

# ------------------------------------------------------------
# 2. Helpers
# ------------------------------------------------------------

to_km2 <- function(x, units, tetrad_km2 = 4) {
  switch(
    units,
    km2 = x,
    hectares = x / 100,
    percent = x * tetrad_km2 / 100,
    proportion = x * tetrad_km2,
    stop("Unsupported units: ", units)
  )
}

from_km2 <- function(x, units, tetrad_km2 = 4) {
  switch(
    units,
    km2 = x,
    hectares = x * 100,
    percent = x * 100 / tetrad_km2,
    proportion = x / tetrad_km2,
    stop("Unsupported units: ", units)
  )
}

safe_numeric <- function(x) {
  suppressWarnings(as.numeric(x))
}

add_conventional_woodland <- function(data,
                                      woodland_col,
                                      open_cols,
                                      eligible,
                                      target_addition_km2) {
  out <- data

  open_matrix_km2 <- map_dfc(
    out[open_cols],
    ~to_km2(pmax(safe_numeric(.x), 0), landcover_units, tetrad_area_km2)
  )

  open_available_km2 <- rowSums(open_matrix_km2, na.rm = TRUE)

  woodland_added_km2 <- ifelse(
    eligible,
    pmin(target_addition_km2, open_available_km2),
    0
  )

  woodland_added_km2[!is.finite(woodland_added_km2)] <- 0

  woodland_old_km2 <- to_km2(
    safe_numeric(out[[woodland_col]]),
    landcover_units,
    tetrad_area_km2
  )

  out[[woodland_col]] <- from_km2(
    pmin(woodland_old_km2 + woodland_added_km2, tetrad_area_km2),
    landcover_units,
    tetrad_area_km2
  )

  # Reduce the permitted open-ground classes in proportion to their available
  # area. Peat/bog columns are never included in open_cols.
  for (column_name in open_cols) {
    old_km2 <- to_km2(
      pmax(safe_numeric(out[[column_name]]), 0),
      landcover_units,
      tetrad_area_km2
    )

    reduction_km2 <- ifelse(
      open_available_km2 > 0,
      woodland_added_km2 * old_km2 / open_available_km2,
      0
    )

    out[[column_name]] <- from_km2(
      pmax(old_km2 - reduction_km2, 0),
      landcover_units,
      tetrad_area_km2
    )
  }

  out$woodland_added_km2 <- woodland_added_km2
  out$woodland_target_met <-
    woodland_added_km2 >= target_addition_km2 - 1e-10
  out$open_available_before_km2 <- open_available_km2

  out
}

add_patch_configuration <- function(data,
                                    woodland_added_km2,
                                    low_canopy_source_col,
                                    patch_count_col,
                                    patch_mean_source_col,
                                    new_patch_size_ha,
                                    increase_low_canopy = FALSE) {
  out <- data

  added_ha <- woodland_added_km2 * 100
  new_patch_count <- ifelse(
    added_ha > 0,
    ceiling((added_ha - 1e-9) / new_patch_size_ha),
    0
  )

  old_patch_count <- pmax(safe_numeric(out[[patch_count_col]]), 0)

  old_patch_mean_ha <- to_km2(
    pmax(safe_numeric(out[[patch_mean_source_col]]), 0),
    patch_size_units,
    tetrad_area_km2
  ) * 100

  # This approximation assumes patch mean * patch count represents existing
  # woodland patch area. A diagnostic below compares it with conventional
  # woodland area so large inconsistencies are visible.
  old_patch_area_ha <- old_patch_mean_ha * old_patch_count
  new_total_patch_count <- old_patch_count + new_patch_count

  new_patch_mean_ha <- ifelse(
    new_total_patch_count > 0,
    (old_patch_area_ha + added_ha) / new_total_patch_count,
    old_patch_mean_ha
  )

  out[[patch_count_col]] <- new_total_patch_count
  out[[patch_mean_source_col]] <- from_km2(
    new_patch_mean_ha / 100,
    patch_size_units,
    tetrad_area_km2
  )

  if (increase_low_canopy) {
    old_low_canopy_km2 <- to_km2(
      pmax(safe_numeric(out[[low_canopy_source_col]]), 0),
      low_canopy_units,
      tetrad_area_km2
    )

    out[[low_canopy_source_col]] <- from_km2(
      pmin(
        old_low_canopy_km2 + woodland_added_km2,
        tetrad_area_km2
      ),
      low_canopy_units,
      tetrad_area_km2
    )
  }

  out$new_patch_count <- new_patch_count
  out$new_patch_target_size_ha <- ifelse(
    added_ha > 0,
    new_patch_size_ha,
    0
  )
  out$patch_count_baseline <- old_patch_count
  out$patch_mean_baseline_ha <- old_patch_mean_ha
  out$patch_mean_scenario_ha <- new_patch_mean_ha
  out$low_canopy_added_ha <- ifelse(
    increase_low_canopy,
    added_ha,
    0
  )

  out
}

increase_ancient_type <- function(data,
                                  ancient_col,
                                  woodland_added_km2,
                                  total_woodland_scenario_km2) {
  out <- data

  ancient_old_km2 <- to_km2(
    pmax(safe_numeric(out[[ancient_col]]), 0),
    ancient_wood_units,
    tetrad_area_km2
  )

  # Some baseline tetrads contain more mapped ancient woodland than the
  # Broadleaved + Conifer total from the separate land-cover dataset. Never
  # "correct" that mismatch by reducing an observed baseline value. Where the
  # conventional-woodland cap is already below baseline ancient woodland, keep
  # ancient_wood unchanged; otherwise add as much of the intervention as fits
  # within total scenario woodland and the 400 ha tetrad area.
  ancient_new_km2 <- pmax(
    ancient_old_km2,
    pmin(
      ancient_old_km2 + woodland_added_km2,
      total_woodland_scenario_km2,
      tetrad_area_km2
    )
  )

  out[[ancient_col]] <- from_km2(
    ancient_new_km2,
    ancient_wood_units,
    tetrad_area_km2
  )

  out$ancient_type_added_km2 <- ancient_new_km2 - ancient_old_km2
  out
}

add_model_aliases <- function(data,
                              tri_source_col,
                              low_canopy_source_col,
                              patch_mean_source_col) {
  data |>
    mutate(
      canopy_roughness = safe_numeric(.data[[tri_source_col]]),
      young_low_canopy_ha = from_km2(
        to_km2(
          safe_numeric(.data[[low_canopy_source_col]]),
          low_canopy_units,
          tetrad_area_km2
        ),
        "hectares",
        tetrad_area_km2
      ),
      woodland_patch_size = from_km2(
        to_km2(
          safe_numeric(.data[[patch_mean_source_col]]),
          patch_size_units,
          tetrad_area_km2
        ),
        "hectares",
        tetrad_area_km2
      )
    )
}

label_scenario <- function(data, scenario_id, scenario_label) {
  data |>
    mutate(
      scenario_id = scenario_id,
      scenario_label = scenario_label
    )
}

# ------------------------------------------------------------
# 3. Load data and validate exact columns
# ------------------------------------------------------------

message("Reading: ", input_path)
baseline <- readRDS(input_path)

if (inherits(baseline, "sf")) {
  baseline <- sf::st_drop_geometry(baseline)
}

required_columns <- c(
  "tetrad_id",
  "easting",
  "northing",
  "Broadleaved",
  "Conifer",
  "ancient_wood",
  "elevation",
  "tri",
  "areahtless5m",
  "patchareamean",
  "patchcount",
  convertible_open_ground_columns,
  peat_column,
  "temp_21",
  "precip_21",
  "temp_61",
  "precip_61"
)

missing_columns <- setdiff(required_columns, names(baseline))

if (length(missing_columns) > 0) {
  stop(
    "The checked input is missing required columns:\n",
    paste(missing_columns, collapse = "\n")
  )
}

climate_columns <- c("temp_21", "precip_21", "temp_61", "precip_61")
baseline <- baseline |>
  mutate(
    tetrad_id = trimws(as.character(.data$tetrad_id)),
    easting = suppressWarnings(as.numeric(.data$easting)),
    northing = suppressWarnings(as.numeric(.data$northing)),
    across(all_of(climate_columns), ~suppressWarnings(as.numeric(.x)))
  )

climate_matrix <- as.matrix(baseline[, climate_columns])
invalid_climate <- !apply(is.finite(climate_matrix), 1, all) |
  !is.finite(baseline$precip_21) | baseline$precip_21 <= 0 |
  !is.finite(baseline$precip_61) | baseline$precip_61 <= 0

if (any(invalid_climate)) {
  if (!file.exists(analysis_data_path)) {
    stop(
      "Climate gaps require validation against the fitted analysis rows, but ",
      "this file is missing: ", analysis_data_path
    )
  }

  analysis_data <- readRDS(analysis_data_path)
  if (inherits(analysis_data, "sf")) {
    analysis_data <- sf::st_drop_geometry(analysis_data)
  }
  analysis_ids <- trimws(as.character(analysis_data$tetrad_id))
  invalid_ids <- baseline$tetrad_id[invalid_climate]
  invalid_model_ids <- intersect(invalid_ids, analysis_ids)
  if (length(invalid_model_ids) > 0L) {
    stop(
      "The scenario input still lacks March-July climate for fitted modelling ",
      "tetrads: ", paste(invalid_model_ids, collapse = ", ")
    )
  }

  valid_donor <- !invalid_climate &
    is.finite(baseline$easting) & is.finite(baseline$northing)
  if (!any(valid_donor)) {
    stop("No complete March-July donor tetrads are available for climate infill.")
  }
  if (any(!is.finite(baseline$easting[invalid_climate]) |
      !is.finite(baseline$northing[invalid_climate]))) {
    stop("At least one climate-gap tetrad lacks usable coordinates.")
  }

  donor_rows <- which(valid_donor)
  target_rows <- which(invalid_climate)
  climate_infill <- vector("list", length(target_rows))

  for (j in seq_along(target_rows)) {
    target_row <- target_rows[[j]]
    squared_distance <-
      (baseline$easting[donor_rows] - baseline$easting[target_row])^2 +
      (baseline$northing[donor_rows] - baseline$northing[target_row])^2
    donor_row <- donor_rows[[which.min(squared_distance)]]
    donor_distance_m <- sqrt(min(squared_distance))

    if (!is.finite(donor_distance_m) ||
        donor_distance_m > climate_infill_maximum_distance_m) {
      stop(
        "No acceptable climate donor was found for tetrad ",
        baseline$tetrad_id[[target_row]], ". Nearest distance: ",
        round(donor_distance_m), " m."
      )
    }

    original_values <- baseline[target_row, climate_columns, drop = FALSE]
    for (climate_column in climate_columns) {
      baseline[[climate_column]][[target_row]] <-
        baseline[[climate_column]][[donor_row]]
    }

    climate_infill[[j]] <- tibble(
      target_tetrad_id = baseline$tetrad_id[[target_row]],
      donor_tetrad_id = baseline$tetrad_id[[donor_row]],
      donor_distance_m = donor_distance_m,
      original_temp_21 = original_values$temp_21,
      original_precip_21 = original_values$precip_21,
      original_temp_61 = original_values$temp_61,
      original_precip_61 = original_values$precip_61,
      filled_temp_21 = baseline$temp_21[[target_row]],
      filled_precip_21 = baseline$precip_21[[target_row]],
      filled_temp_61 = baseline$temp_61[[target_row]],
      filled_precip_61 = baseline$precip_61[[target_row]]
    )
  }

  climate_infill <- bind_rows(climate_infill)
  write_csv(
    climate_infill,
    file.path(output_dir, "March_July_scenario_climate_nearest_infill.csv")
  )

  if (any(climate_infill$donor_distance_m >
      climate_infill_warning_distance_m)) {
    warning(
      "Some prediction-only climate gaps used a donor more than ",
      climate_infill_warning_distance_m / 1000,
      " km away. Inspect March_July_scenario_climate_nearest_infill.csv."
    )
  }

  # Keep explicit breeding-season aliases synchronised where present.
  breeding_aliases <- c(
    temp_breed_21 = "temp_21",
    precip_breed_21 = "precip_21",
    temp_breed_61 = "temp_61",
    precip_breed_61 = "precip_61"
  )
  for (alias in intersect(names(breeding_aliases), names(baseline))) {
    baseline[[alias]][target_rows] <- baseline[[breeding_aliases[[alias]]]][target_rows]
  }

  message(
    "Filled March-July climate for ", length(target_rows),
    " prediction-only tetrads using nearest complete tetrads."
  )
} else {
  write_csv(
    tibble(
      target_tetrad_id = character(),
      donor_tetrad_id = character(),
      donor_distance_m = numeric()
    ),
    file.path(output_dir, "March_July_scenario_climate_nearest_infill.csv")
  )
}

climate_matrix <- as.matrix(baseline[, climate_columns])
if (any(!is.finite(climate_matrix)) ||
    any(baseline$precip_21 <= 0 | baseline$precip_61 <= 0)) {
  stop("March-July climate values remain invalid after prediction-surface infill.")
}

if (all(c(
  "temp_breed_21", "precip_breed_21",
  "temp_breed_61", "precip_breed_61"
) %in% names(baseline))) {
  climate_alias_checks <- c(
    isTRUE(all.equal(baseline$temp_21, baseline$temp_breed_21,
      check.attributes = FALSE)),
    isTRUE(all.equal(baseline$precip_21, baseline$precip_breed_21,
      check.attributes = FALSE)),
    isTRUE(all.equal(baseline$temp_61, baseline$temp_breed_61,
      check.attributes = FALSE)),
    isTRUE(all.equal(baseline$precip_61, baseline$precip_breed_61,
      check.attributes = FALSE))
  )
  if (!all(climate_alias_checks)) {
    stop(
      "The model-facing climate fields are not identical to their March-July ",
      "source fields."
    )
  }
}

message("Validated corrected March-July climate for ", nrow(baseline), " tetrads.")

# These are fixed mappings, not alternative names:
#   source `tri`             -> GAM predictor `canopy_roughness`
#   source `areahtless5m`    -> GAM predictor `young_low_canopy_ha`
#   source `patchareamean`   -> GAM predictor `woodland_patch_size`
broadleaved_col <- "Broadleaved"
conifer_col <- "Conifer"
ancient_col <- "ancient_wood"
elevation_col <- "elevation"
tri_source_col <- "tri"
low_canopy_source_col <- "areahtless5m"
patch_mean_source_col <- "patchareamean"
patch_count_col <- "patchcount"
open_cols <- convertible_open_ground_columns
peat_cols <- peat_column

message("Validated exact source columns.")
message("  Woodland: Broadleaved, Conifer, ancient_wood")
message("  Structure: tri, areahtless5m, patchareamean, patchcount")
message("  GAM mappings: tri -> canopy_roughness; ",
        "areahtless5m -> young_low_canopy_ha; ",
        "patchareamean -> woodland_patch_size")
message("  Convertible open ground: ", paste(open_cols, collapse = ", "))
message("  Bog constraint: ", peat_column)

# ------------------------------------------------------------
# 4. Baseline quantities and eligibility masks
# ------------------------------------------------------------

broadleaved_baseline_km2 <- to_km2(
  safe_numeric(baseline[[broadleaved_col]]),
  landcover_units,
  tetrad_area_km2
)

conifer_baseline_km2 <- to_km2(
  safe_numeric(baseline[[conifer_col]]),
  landcover_units,
  tetrad_area_km2
)

existing_woodland_km2 <- pmax(
  broadleaved_baseline_km2 + conifer_baseline_km2,
  0
)

# Unit/range guard. A tetrad is 4 km2. Values materially above that indicate
# that landcover_units is wrong or the woodland layers overlap unexpectedly.
if (max(existing_woodland_km2, na.rm = TRUE) >
    tetrad_area_km2 * 1.05) {
  stop(
    "Converted Broadleaved + Conifer exceeds the tetrad area. ",
    "Check landcover_units before generating scenarios. Maximum converted ",
    "woodland area: ",
    signif(max(existing_woodland_km2, na.rm = TRUE), 5),
    " km2."
  )
}

elevation_m <- safe_numeric(baseline[[elevation_col]])

peat_present_matrix <- map_dfc(
  baseline[peat_cols],
  ~safe_numeric(.x) > 0
)

mapped_peat_present <- rowSums(
  as.data.frame(peat_present_matrix),
  na.rm = TRUE
) > 0

if (!exclude_tetrad_if_any_mapped_peat) {
  warning(
    "exclude_tetrad_if_any_mapped_peat is FALSE. This script currently has ",
    "no within-tetrad peat mask, so a less conservative rule is not implemented."
  )
}

tree_creation_eligible <- is.finite(elevation_m) &
  elevation_m <= maximum_elevation_m &
  !mapped_peat_present

baseline_tri <- safe_numeric(baseline[[tri_source_col]])

baseline <- baseline |>
  mutate(
    existing_woodland_km2 = existing_woodland_km2,
    elevation_constraint_pass = is.finite(elevation_m) &
      elevation_m <= maximum_elevation_m,
    mapped_peat_present = mapped_peat_present,
    tree_creation_eligible = tree_creation_eligible
  ) |>
  add_model_aliases(
    tri_source_col,
    low_canopy_source_col,
    patch_mean_source_col
  )

# ------------------------------------------------------------
# 5. Construct the seven scenarios
# ------------------------------------------------------------

# 1. Baseline
scenario_1 <- baseline |>
  mutate(
    woodland_added_km2 = 0,
    woodland_target_met = FALSE,
    open_available_before_km2 = NA_real_,
    new_patch_count = 0,
    new_patch_target_size_ha = 0,
    low_canopy_added_ha = 0,
    tri_increment_applied = 0,
    ancient_type_added_km2 = 0
  ) |>
  label_scenario(
    "baseline",
    "Baseline"
  )

# Broadleaved expansion base used by Scenarios 2, 4, 6 and 7.
broadleaved_expanded_base <- baseline |>
  add_conventional_woodland(
    woodland_col = broadleaved_col,
    open_cols = open_cols,
    eligible = tree_creation_eligible,
    target_addition_km2 = target_woodland_addition_km2
  )

# Conifer expansion uses the identical opportunity mask and target addition.
conifer_expanded_base <- baseline |>
  add_conventional_woodland(
    woodland_col = conifer_col,
    open_cols = open_cols,
    eligible = tree_creation_eligible,
    target_addition_km2 = target_woodland_addition_km2
  )

# 2. Broadleaved expansion. Patch metrics remain at baseline because a
# defensible landscape-level change cannot be derived from the added area.
scenario_2 <- broadleaved_expanded_base |>
  add_model_aliases(
    tri_source_col,
    low_canopy_source_col,
    patch_mean_source_col
  ) |>
  mutate(
    new_patch_count = 0,
    new_patch_target_size_ha = 0,
    low_canopy_added_ha = 0,
    tri_increment_applied = 0,
    ancient_type_added_km2 = 0
  ) |>
  label_scenario(
    "broadleaved_expansion",
    "Broadleaved woodland expansion"
  )

# 3. Conifer expansion. Patch metrics remain at baseline.
scenario_3 <- conifer_expanded_base |>
  add_model_aliases(
    tri_source_col,
    low_canopy_source_col,
    patch_mean_source_col
  ) |>
  mutate(
    new_patch_count = 0,
    new_patch_target_size_ha = 0,
    low_canopy_added_ha = 0,
    tri_increment_applied = 0,
    ancient_type_added_km2 = 0
  ) |>
  label_scenario(
    "conifer_expansion",
    "Conifer woodland expansion"
  )

# 4. Scattered regeneration: up to 100 0.4 ha patches for a full addition,
# with the added woodland also represented as low-canopy habitat.
scenario_4 <- broadleaved_expanded_base |>
  add_patch_configuration(
    woodland_added_km2 = broadleaved_expanded_base$woodland_added_km2,
    low_canopy_source_col = low_canopy_source_col,
    patch_count_col = patch_count_col,
    patch_mean_source_col = patch_mean_source_col,
    new_patch_size_ha = scattered_new_patch_size_ha,
    increase_low_canopy = TRUE
  ) |>
  add_model_aliases(
    tri_source_col,
    low_canopy_source_col,
    patch_mean_source_col
  ) |>
  mutate(
    tri_increment_applied = 0,
    ancient_type_added_km2 = 0
  ) |>
  label_scenario(
    "scattered_regeneration",
    "Scattered regeneration woodland"
  )

# 5. Ancient-type broadleaved expansion. Leave patch metrics, low canopy and
# TRI unchanged, and add ancient_wood by the conventional woodland addition.
expanded_broadleaved_km2 <- to_km2(
  safe_numeric(broadleaved_expanded_base[[broadleaved_col]]),
  landcover_units,
  tetrad_area_km2
)

expanded_conifer_km2 <- to_km2(
  safe_numeric(broadleaved_expanded_base[[conifer_col]]),
  landcover_units,
  tetrad_area_km2
)

scenario_5 <- broadleaved_expanded_base |>
  add_model_aliases(
    tri_source_col,
    low_canopy_source_col,
    patch_mean_source_col
  ) |>
  increase_ancient_type(
    ancient_col = ancient_col,
    woodland_added_km2 = broadleaved_expanded_base$woodland_added_km2,
    total_woodland_scenario_km2 =
      expanded_broadleaved_km2 + expanded_conifer_km2
  ) |>
  mutate(
    new_patch_count = 0,
    new_patch_target_size_ha = 0,
    low_canopy_added_ha = 0,
    tri_increment_applied = 0
  ) |>
  label_scenario(
    "ancient_type_expansion",
    "Ancient-type broadleaved expansion"
  )

scenario_list <- list(
  baseline = scenario_1,
  broadleaved_expansion = scenario_2,
  conifer_expansion = scenario_3,
  scattered_regeneration = scenario_4,
  ancient_type_expansion = scenario_5
)

# ------------------------------------------------------------
# 6. Validation
# ------------------------------------------------------------

expected_rows <- nrow(baseline)

if (any(map_int(scenario_list, nrow) != expected_rows)) {
  stop("At least one scenario has a different number of rows from baseline.")
}

# Expansion scenarios must add identical areas in identical tetrads.
expansion_additions <- list(
  scenario_2$woodland_added_km2,
  scenario_3$woodland_added_km2,
  scenario_4$woodland_added_km2,
  scenario_5$woodland_added_km2
)

if (!all(map_lgl(
  expansion_additions[-1],
  ~isTRUE(all.equal(
    expansion_additions[[1]],
    .x,
    check.attributes = FALSE
  ))
))) {
  stop(
    "The expansion scenarios do not contain identical woodland additions."
  )
}

# Conventional and ancient-type expansion must leave all patch metrics at
# baseline. Manipulating the fitted patch-size smooth produced unstable,
# biologically implausible scenario predictions.
fixed_patch_scenarios <- list(
  broadleaved_expansion = scenario_2,
  conifer_expansion = scenario_3,
  ancient_type_expansion = scenario_5
)

for (scenario_name in names(fixed_patch_scenarios)) {
  this_data <- fixed_patch_scenarios[[scenario_name]]

  for (patch_variable in c(
    patch_count_col,
    patch_mean_source_col,
    "woodland_patch_size"
  )) {
    if (!isTRUE(all.equal(
      safe_numeric(this_data[[patch_variable]]),
      safe_numeric(baseline[[patch_variable]]),
      check.attributes = FALSE
    ))) {
      stop(
        scenario_name,
        " changes patch variable ",
        patch_variable,
        "; it must remain at baseline."
      )
    }
  }
}

if (max(scenario_4$new_patch_count, na.rm = TRUE) > 100) {
  stop("Scattered regeneration creates more than 100 new patches in a tetrad.")
}

# Ancient-type expansion must never reduce the existing ancient_wood value.
ancient_baseline_km2_check <- to_km2(
  safe_numeric(baseline[[ancient_col]]),
  ancient_wood_units,
  tetrad_area_km2
)

ancient_scenario_km2_check <- to_km2(
  safe_numeric(scenario_5[[ancient_col]]),
  ancient_wood_units,
  tetrad_area_km2
)

if (any(
  ancient_scenario_km2_check <
    ancient_baseline_km2_check - 1e-10,
  na.rm = TRUE
)) {
  stop(
    "Ancient-type scenario validation failed: ancient_wood decreases ",
    "in at least one tetrad. Check ancient_wood_units."
  )
}

if (any(
  scenario_5$ancient_type_added_km2 < -1e-10,
  na.rm = TRUE
)) {
  stop(
    "Ancient-type scenario validation failed: a negative addition was found."
  )
}

# Where the full woodland target was achievable, the ancient-type addition
# should normally equal the conventional woodland addition. The cap can make
# it smaller only where baseline ancient woodland is already inconsistent with
# total conventional woodland.
ancient_addition_check <- tibble(
  woodland_added_km2 = scenario_5$woodland_added_km2,
  ancient_type_added_km2 = scenario_5$ancient_type_added_km2,
  difference_km2 =
    scenario_5$ancient_type_added_km2 -
    scenario_5$woodland_added_km2
)

# No new conventional woodland may be added in constrained tetrads.
for (scenario_name in c(
  "broadleaved_expansion",
  "conifer_expansion",
  "scattered_regeneration",
  "ancient_type_expansion"
)) {
  this_data <- scenario_list[[scenario_name]]

  if (any(
    this_data$woodland_added_km2 > 0 &
      !this_data$tree_creation_eligible,
    na.rm = TRUE
  )) {
    stop("Constraint failure in scenario: ", scenario_name)
  }
}

# The fitted GAMs use `canopy_roughness`, not the source field `tri`.
if (!isTRUE(all.equal(
  safe_numeric(scenario_list$baseline$canopy_roughness),
  safe_numeric(scenario_list$baseline$tri),
  check.attributes = FALSE
))) {
  stop("canopy_roughness is not identical to tri in the baseline.")
}

# Check scenario values against the observed baseline ranges. Values above the
# training maximum are not automatically wrong, but must be reported.
range_checks <- tibble(
  variable = c(
    broadleaved_col,
    conifer_col,
    ancient_col,
    low_canopy_source_col,
    patch_mean_source_col,
    patch_count_col,
    tri_source_col
  )
) |>
  filter(!is.na(variable)) |>
  distinct() |>
  mutate(
    baseline_min = map_dbl(
      variable,
      ~min(safe_numeric(baseline[[.x]]), na.rm = TRUE)
    ),
    baseline_max = map_dbl(
      variable,
      ~max(safe_numeric(baseline[[.x]]), na.rm = TRUE)
    )
  )

extrapolation_checks <- imap_dfr(
  scenario_list,
  function(data, scenario_name) {
    range_checks |>
      mutate(
        scenario_id = scenario_name,
        scenario_min = map_dbl(
          variable,
          ~min(safe_numeric(data[[.x]]), na.rm = TRUE)
        ),
        scenario_max = map_dbl(
          variable,
          ~max(safe_numeric(data[[.x]]), na.rm = TRUE)
        ),
        n_below_baseline_range = map_int(
          variable,
          ~sum(
            safe_numeric(data[[.x]]) < baseline_min[variable == .x],
            na.rm = TRUE
          )
        ),
        n_above_baseline_range = map_int(
          variable,
          ~sum(
            safe_numeric(data[[.x]]) > baseline_max[variable == .x],
            na.rm = TRUE
          )
        )
      )
  }
)

# Diagnose whether mean patch size * patch count is approximately consistent
# with conventional woodland area in the baseline data.
baseline_patch_area_ha <- from_km2(
  to_km2(
    safe_numeric(baseline[[patch_mean_source_col]]),
    patch_size_units,
    tetrad_area_km2
  ),
  "hectares",
  tetrad_area_km2
) * pmax(safe_numeric(baseline[[patch_count_col]]), 0)

patch_consistency <- tibble(
  baseline_woodland_ha = existing_woodland_km2 * 100,
  patch_mean_times_count_ha = baseline_patch_area_ha,
  ratio_patch_area_to_woodland = if_else(
    baseline_woodland_ha > 0,
    patch_mean_times_count_ha / baseline_woodland_ha,
    NA_real_
  )
) |>
  summarise(
    n = n(),
    median_ratio = median(ratio_patch_area_to_woodland, na.rm = TRUE),
    q10_ratio = quantile(
      ratio_patch_area_to_woodland,
      0.10,
      na.rm = TRUE,
      names = FALSE
    ),
    q90_ratio = quantile(
      ratio_patch_area_to_woodland,
      0.90,
      na.rm = TRUE,
      names = FALSE
    ),
    correlation = cor(
      baseline_woodland_ha,
      patch_mean_times_count_ha,
      use = "complete.obs"
    )
  )

# ------------------------------------------------------------
# 7. Summaries and outputs
# ------------------------------------------------------------

scenario_summary <- imap_dfr(
  scenario_list,
  function(data, scenario_name) {
    tibble(
      scenario_id = scenario_name,
      scenario_label = unique(data$scenario_label)[1],
      n_tetrads = nrow(data),
      n_tree_creation_eligible =
        sum(data$tree_creation_eligible, na.rm = TRUE),
      n_excluded_above_600m =
        sum(!data$elevation_constraint_pass, na.rm = TRUE),
      n_excluded_mapped_peat =
        sum(data$mapped_peat_present, na.rm = TRUE),
      n_woodland_additions =
        sum(data$woodland_added_km2 > 0, na.rm = TRUE),
      total_woodland_added_km2 =
        sum(data$woodland_added_km2, na.rm = TRUE),
      mean_TRI_increase =
        mean(data$tri_increment_applied, na.rm = TRUE),
      total_low_canopy_added_ha =
        sum(data$low_canopy_added_ha, na.rm = TRUE),
      total_new_patches =
        sum(data$new_patch_count, na.rm = TRUE),
      total_ancient_type_added_km2 =
        sum(data$ancient_type_added_km2, na.rm = TRUE)
    )
  }
)

eligibility_summary <- tibble(
  n_tetrads = nrow(baseline),
  n_at_or_below_600m =
    sum(baseline$elevation_constraint_pass, na.rm = TRUE),
  n_above_600m =
    sum(!baseline$elevation_constraint_pass, na.rm = TRUE),
  n_with_mapped_peat =
    sum(baseline$mapped_peat_present, na.rm = TRUE),
  n_tree_creation_eligible =
    sum(baseline$tree_creation_eligible, na.rm = TRUE)
)

metadata <- tibble(
  setting = c(
    "input_path",
    "tetrad_area_km2",
    "target_woodland_addition_km2",
    "maximum_elevation_m",
    "peat_columns",
    "convertible_open_ground_columns",
    "normal_new_patch_size_ha",
    "scattered_new_patch_size_ha",
    "landcover_units",
    "ancient_wood_units",
    "low_canopy_units",
    "patch_size_units"
  ),
  value = c(
    input_path,
    tetrad_area_km2,
    target_woodland_addition_km2,
    maximum_elevation_m,
    paste(peat_cols, collapse = "; "),
    paste(open_cols, collapse = "; "),
    normal_new_patch_size_ha,
    scattered_new_patch_size_ha,
    landcover_units,
    ancient_wood_units,
    low_canopy_units,
    patch_size_units
  )
)

# Save each scenario separately so R never needs to hold seven duplicated copies
# when predictions are later run one scenario at a time.
walk2(
  scenario_list,
  names(scenario_list),
  function(data, scenario_name) {
    saveRDS(
      data,
      file.path(
        output_dir,
        paste0("predictors_", scenario_name, ".rds")
      ),
      compress = FALSE
    )
  }
)

write_csv(
  scenario_summary,
  file.path(output_dir, "scenario_summary.csv")
)

write_csv(
  eligibility_summary,
  file.path(output_dir, "scenario_eligibility_summary.csv")
)

write_csv(
  extrapolation_checks,
  file.path(output_dir, "scenario_extrapolation_checks.csv")
)

write_csv(
  patch_consistency,
  file.path(output_dir, "patch_metric_consistency_check.csv")
)

write_csv(
  ancient_addition_check,
  file.path(output_dir, "ancient_type_addition_check.csv")
)

write_csv(
  metadata,
  file.path(output_dir, "scenario_metadata.csv")
)

message("\nScenario generation complete.")
message("Outputs saved to:")
message(output_dir)
message("\nScenario summary:")
print(scenario_summary, width = Inf)
message("\nEligibility summary:")
print(eligibility_summary, width = Inf)
message("\nPatch-metric consistency check:")
print(patch_consistency, width = Inf)
message(
  "\nIMPORTANT: inspect scenario_extrapolation_checks.csv and ",
  "patch_metric_consistency_check.csv before running predictions."
)
