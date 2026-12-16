# ============================================================
# 14_preprocess_management_scenario_rasters_for_shiny.R
#
# Convert the five retained woodland-scenario prediction outputs into
# lightweight,
# pre-projected GeoTIFF rasters for the Woodland Opportunities Shiny app.
#
# Run after:
#   08_generate_woodland_scenarios.R
#   13_predict_seven_woodland_scenarios_current_future.R
#
# The script reads one prediction file at a time, writes one GeoTIFF per
# species/index x climate x scenario. It retains the abundance rasters needed
# for area summaries and also creates signed absolute-change rasters for the
# national maps, always relative to the baseline for the same climate.
#
#   management_raster_lookup.rds
#   management_raster_lookup.csv
#
# It also creates a composite bird index using a common species-specific scale
# across all scenarios and both climate periods.
# ============================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(purrr)
  library(readr)
  library(tibble)
  library(tidyr)
  library(terra)
})

# ------------------------------------------------------------
# 1. Paths
# ------------------------------------------------------------

project_dir <- Sys.getenv("WO_DATA_DIR", "model_data")
deployment_dir <- file.path(
  project_dir,
  "shiny app",
  "deployment_folder"
)

prediction_dir <- file.path(
  project_dir,
  "dj_outputs/predictions/seven_woodland_scenarios_v2"
)

preprocessed_dir <- file.path(
  deployment_dir,
  "dj_data/checked_inputs/shiny_preprocessed"
)

raster_dir <- file.path(
  preprocessed_dir,
  "management_scenario_rasters"
)

absolute_change_raster_dir <- file.path(
  preprocessed_dir,
  "management_scenario_absolute_change_rasters"
)

woodland_addition_raster_dir <- file.path(
  preprocessed_dir,
  "woodland_addition_rasters"
)

dir.create(preprocessed_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(raster_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(
  absolute_change_raster_dir,
  recursive = TRUE,
  showWarnings = FALSE
)
dir.create(
  woodland_addition_raster_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

lookup_rds <- file.path(
  preprocessed_dir,
  "management_raster_lookup.rds"
)

lookup_csv <- file.path(
  preprocessed_dir,
  "management_raster_lookup.csv"
)

# Remove only this workflow's old rasters. Existing app rasters are untouched.
old_rasters <- list.files(
  raster_dir,
  pattern = "\\.tif$",
  full.names = TRUE
)

if (length(old_rasters) > 0) {
  unlink(old_rasters)
}

old_absolute_change_rasters <- list.files(
  absolute_change_raster_dir,
  pattern = "\\.tif$",
  full.names = TRUE
)

woodland_addition_lookup_rds <- file.path(
  preprocessed_dir,
  "woodland_addition_lookup.rds"
)

woodland_addition_lookup_csv <- file.path(
  preprocessed_dir,
  "woodland_addition_lookup.csv"
)

if (length(old_absolute_change_rasters) > 0) {
  unlink(old_absolute_change_rasters)
}

old_woodland_addition_rasters <- list.files(
  woodland_addition_raster_dir,
  pattern = "\\.tif$",
  full.names = TRUE
)

if (length(old_woodland_addition_rasters) > 0) {
  unlink(old_woodland_addition_rasters)
}

# ------------------------------------------------------------
# 2. Expected files and labels
# ------------------------------------------------------------

scenario_ids <- c(
  "baseline",
  "broadleaved_expansion",
  "conifer_expansion",
  "scattered_regeneration",
  "ancient_type_expansion"
)

scenario_labels <- c(
  baseline = "Baseline",
  broadleaved_expansion = "Broadleaved woodland expansion",
  conifer_expansion = "Conifer woodland expansion",
  scattered_regeneration = "Low-canopy young woodland",
  ancient_type_expansion = "Structurally complex woodland"
)

climate_ids <- c("current", "future_2061_2080")

climate_labels <- c(
  current = "Current climate",
  future_2061_2080 = "Climate 2061–2080"
)

species_names <- c(
  WW = "Willow Warbler",
  RT = "Redstart",
  ST = "Song Thrush",
  WO = "Wood Warbler",
  SF = "Spotted Flycatcher",
  BF = "Bullfinch",
  GW = "Garden Warbler",
  MT = "Mistle Thrush",
  TP = "Tree Pipit",
  COMPOSITE = "Composite bird index"
)

expected_files <- tidyr::crossing(
  climate_id = climate_ids,
  scenario_id = scenario_ids
) |>
  mutate(
    prediction_path = file.path(
      prediction_dir,
      paste0(
        "predictions_",
        climate_id,
        "__",
        scenario_id,
        ".rds"
      )
    )
  )

missing_files <- expected_files$prediction_path[
  !file.exists(expected_files$prediction_path)
]

if (length(missing_files) > 0) {
  stop(
    "The following prediction files are missing:\n",
    paste(missing_files, collapse = "\n"),
    "\nRun Script 13 to completion before preprocessing the maps."
  )
}

read_predictions <- function(path) {
  data <- readRDS(path)

  if (inherits(data, "sf")) {
    data <- sf::st_drop_geometry(data)
  }

  required <- c(
    "tetrad_id",
    "easting",
    "northing",
    "species",
    "prediction"
  )

  missing <- setdiff(required, names(data))

  if (length(missing) > 0) {
    stop(
      "Prediction file is missing columns: ",
      paste(missing, collapse = ", "),
      "\nFile: ", path
    )
  }

  data |>
    transmute(
      tetrad_id = as.character(tetrad_id),
      easting = as.numeric(easting),
      northing = as.numeric(northing),
      species = as.character(species),
      prediction = pmax(as.numeric(prediction), 0),
      baseline_prediction = if (
        "baseline_prediction" %in% names(data)
      ) {
        pmax(as.numeric(baseline_prediction), 0)
      } else {
        pmax(as.numeric(prediction), 0)
      },
      absolute_change = if (
        "absolute_change" %in% names(data)
      ) {
        as.numeric(absolute_change)
      } else {
        0
      },
      woodland_added_ha = if (
        "woodland_added_km2" %in% names(data)
      ) {
        100 * pmax(as.numeric(woodland_added_km2), 0)
      } else {
        0
      }
    ) |>
    filter(
      is.finite(easting),
      is.finite(northing),
      is.finite(prediction),
      !is.na(species)
    )
}

# ------------------------------------------------------------
# 3. First pass: shared plotting scale for every species
# ------------------------------------------------------------

message("First pass: calculating baseline-derived species scales...")

file_species_scales <- purrr::pmap_dfr(
  expected_files,
  function(climate_id, scenario_id, prediction_path) {
    data <- read_predictions(prediction_path)

    answer <- data |>
      group_by(species) |>
      summarise(
        q99_file = quantile(
          prediction,
          0.99,
          na.rm = TRUE,
          names = FALSE
        ),
        max_file = max(prediction, na.rm = TRUE),
        .groups = "drop"
      ) |>
      mutate(
        climate_id = climate_id,
        scenario_id = scenario_id,
        prediction_path = prediction_path
      )

    rm(data)
    gc(full = TRUE)
    answer
  }
)

# Use only the two baseline maps (current and future climate) to define the
# shared scale. Previously, the largest q99 across every intervention was used.
# A very large prediction in one scenario could then stretch the scale and
# make all ordinary maps appear white. The baseline-derived scale remains
# common to every map for a species, while intervention values above it are
# deliberately clipped to the darkest colour.
species_scales <- file_species_scales |>
  filter(scenario_id == "baseline") |>
  group_by(species) |>
  summarise(
    q99_species = max(q99_file, na.rm = TRUE),
    max_species = max(max_file, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    q99_species = if_else(
      is.finite(q99_species) & q99_species > 0,
      q99_species,
      max_species
    ),
    q99_species = if_else(
      is.finite(q99_species) & q99_species > 0,
      q99_species,
      1
    )
  )

# Composite index is always on a 0-1 scale.
species_scales <- bind_rows(
  species_scales,
  tibble(
    species = "COMPOSITE",
    q99_species = 1,
    max_species = 1
  )
)

write_csv(
  file_species_scales,
  file.path(
    preprocessed_dir,
    "management_raster_file_species_scales.csv"
  )
)

add_composite_index <- function(prediction_data) {
  composite_data <- prediction_data |>
    left_join(
      species_scales |>
        filter(species != "COMPOSITE") |>
        select(species, q99_species),
      by = "species"
    ) |>
    mutate(
      scaled_prediction = pmin(prediction / q99_species, 1),
      scaled_baseline = pmin(
        baseline_prediction / q99_species,
        1
      )
    ) |>
    group_by(tetrad_id, easting, northing) |>
    summarise(
      prediction = mean(scaled_prediction, na.rm = TRUE),
      baseline_prediction = mean(scaled_baseline, na.rm = TRUE),
      absolute_change = prediction - baseline_prediction,
      .groups = "drop"
    ) |>
    mutate(species = "COMPOSITE")

  bind_rows(prediction_data, composite_data) |>
    mutate(
      percent_change_from_baseline = if_else(
        is.finite(baseline_prediction) & baseline_prediction > 0,
        100 * (prediction - baseline_prediction) / baseline_prediction,
        NA_real_
      )
    )
}

# ------------------------------------------------------------
# 2b. Achieved woodland addition for maps and area summaries
# ------------------------------------------------------------

message("Writing achieved-woodland-addition rasters...")

woodland_addition_lookup <- purrr::map_dfr(
  scenario_ids[scenario_ids != "baseline"],
  function(scenario_id_value) {
    prediction_path <- expected_files |>
      filter(
        climate_id == "current",
        scenario_id == scenario_id_value
      ) |>
      pull(prediction_path)

    addition_data <- read_predictions(prediction_path) |>
      arrange(species) |>
      group_by(tetrad_id, easting, northing) |>
      summarise(
        woodland_added_ha = first(woodland_added_ha),
        .groups = "drop"
      )

    addition_raster_27700 <- terra::rast(
      addition_data |>
        select(easting, northing, woodland_added_ha),
      type = "xyz",
      crs = "EPSG:27700"
    )

    filename <- paste0(
      gsub("[^A-Za-z0-9_]+", "_", scenario_id_value),
      "__woodland_added_ha.tif"
    )

    terra::writeRaster(
      addition_raster_27700,
      file.path(woodland_addition_raster_dir, filename),
      overwrite = TRUE,
      datatype = "FLT4S",
      gdal = c("COMPRESS=DEFLATE", "PREDICTOR=3", "ZLEVEL=6")
    )

    addition_data |>
      summarise(
        scenario_id = scenario_id_value,
        scenario_label = unname(scenario_labels[[scenario_id_value]]),
        raster_rel_path = gsub(
          "\\\\",
          "/",
          file.path(
            "dj_data", "checked_inputs", "shiny_preprocessed",
            "woodland_addition_rasters", filename
          )
        ),
        n_tetrads = n(),
        n_no_addition = sum(woodland_added_ha <= 0.001),
        n_less_than_40_ha = sum(
          woodland_added_ha > 0.001 & woodland_added_ha < 39.999
        ),
        n_full_40_ha = sum(woodland_added_ha >= 39.999),
        total_added_ha = sum(woodland_added_ha),
        mean_added_ha = mean(woodland_added_ha),
        median_added_ha = median(woodland_added_ha),
        .groups = "drop"
      )
  }
)

saveRDS(woodland_addition_lookup, woodland_addition_lookup_rds)
write_csv(woodland_addition_lookup, woodland_addition_lookup_csv)

# Species- and climate-specific reference abundance used only for displaying
# map change. Raw absolute-change rasters remain unchanged for area summaries.
baseline_reference_scales <- purrr::pmap_dfr(
  expected_files |>
    filter(scenario_id == "baseline"),
  function(climate_id, scenario_id, prediction_path) {
    read_predictions(prediction_path) |>
      add_composite_index() |>
      group_by(species) |>
      summarise(
        baseline_q95_reference = quantile(
          baseline_prediction,
          0.95,
          na.rm = TRUE,
          names = FALSE
        ),
        baseline_max_reference = max(
          baseline_prediction,
          na.rm = TRUE
        ),
        .groups = "drop"
      ) |>
      mutate(climate_id = .env$climate_id)
  }
) |>
  mutate(
    baseline_q95_reference = if_else(
      is.finite(baseline_q95_reference) & baseline_q95_reference > 0,
      baseline_q95_reference,
      baseline_max_reference
    ),
    baseline_q95_reference = if_else(
      is.finite(baseline_q95_reference) & baseline_q95_reference > 0,
      baseline_q95_reference,
      1
    )
  )

# All scenarios for a species x climate share one symmetric display limit, so
# colours can be compared directly between woodland interventions. The limit
# is the largest scenario-level 95th percentile within that climate, retaining
# robustness to isolated extreme tetrads.
message("Calculating shared species-by-climate display scales...")

file_absolute_change_scales <- purrr::pmap_dfr(
  expected_files |>
    filter(scenario_id != "baseline"),
  function(climate_id, scenario_id, prediction_path) {
    map_data <- read_predictions(prediction_path) |>
      add_composite_index()

    answer <- map_data |>
      group_by(species) |>
      summarise(
        q95_absolute_change_file = quantile(
          abs(absolute_change),
          0.95,
          na.rm = TRUE,
          names = FALSE
        ),
        max_absolute_change_file = max(
          abs(absolute_change),
          na.rm = TRUE
        ),
        .groups = "drop"
      ) |>
      mutate(
        climate_id = climate_id,
        scenario_id = scenario_id
      )

    rm(map_data)
    gc(full = TRUE)
    answer
  }
)

absolute_change_scales <- file_absolute_change_scales |>
  group_by(species, climate_id) |>
  summarise(
    display_absolute_change_limit = max(
      q95_absolute_change_file,
      na.rm = TRUE
    ),
    max_absolute_change = max(
      max_absolute_change_file,
      na.rm = TRUE
    ),
    .groups = "drop"
  ) |>
  mutate(
    display_absolute_change_limit = if_else(
      is.finite(display_absolute_change_limit) &
        display_absolute_change_limit > 0,
      display_absolute_change_limit,
      max_absolute_change
    ),
    display_absolute_change_limit = if_else(
      is.finite(display_absolute_change_limit) &
        display_absolute_change_limit > 0,
      display_absolute_change_limit,
      1
    )
  )

write_csv(
  file_absolute_change_scales,
  file.path(
    preprocessed_dir,
    "management_raster_file_absolute_change_scales.csv"
  )
)

# ------------------------------------------------------------
# 4. Raster helper
# ------------------------------------------------------------

safe_name <- function(x) {
  x |>
    gsub("[^A-Za-z0-9_]+", "_", x = _) |>
    gsub("_+", "_", x = _) |>
    gsub("^_|_$", "", x = _)
}

write_one_raster <- function(data, species, climate_id, scenario_id) {
  species_code <- as.character(species)

  q99 <- species_scales |>
    filter(species == species_code) |>
    pull(q99_species)

  if (length(q99) != 1 || !is.finite(q99) || q99 <= 0) {
    q99 <- 1
  }

  baseline_q95_reference <- baseline_reference_scales |>
    filter(
      species == species_code,
      climate_id == .env$climate_id
    ) |>
    pull(baseline_q95_reference)

  if (
    length(baseline_q95_reference) != 1 ||
      !is.finite(baseline_q95_reference) ||
      baseline_q95_reference <= 0
  ) {
    stop(
      "No valid baseline abundance reference for ",
      species_code, " / ", climate_id
    )
  }

  display_absolute_change_limit <- absolute_change_scales |>
    filter(
      species == species_code,
      climate_id == .env$climate_id
    ) |>
    pull(display_absolute_change_limit)

  if (
    length(display_absolute_change_limit) != 1 ||
      !is.finite(display_absolute_change_limit) ||
      display_absolute_change_limit <= 0
  ) {
    display_absolute_change_limit <- 1
  }

  species_data <- data |>
    filter(species == species_code)

  if (nrow(species_data) == 0) {
    stop(
      "No prediction rows for ",
      species_code, " / ", climate_id, " / ", scenario_id
    )
  }

  filename <- NA_character_
  raster_rel_path <- NA_character_
  absolute_change_filename <- NA_character_
  absolute_change_raster_rel_path <- NA_character_

  if (scenario_id == "baseline") {
    # Only same-climate baseline abundance is deployed. Scenario abundance is
    # reconstructed from baseline and absolute change inside the app.
    raster_27700 <- terra::rast(
      species_data |>
        transmute(
          easting,
          northing,
          prediction
        ),
      type = "xyz",
      crs = "EPSG:27700"
    )

    raster_3857 <- terra::project(
      raster_27700,
      "EPSG:3857",
      method = "bilinear"
    )

    filename <- paste0(
      safe_name(species_code),
      "__",
      safe_name(climate_id),
      "__baseline.tif"
    )

    terra::writeRaster(
      raster_3857,
      file.path(raster_dir, filename),
      overwrite = TRUE,
      gdal = c(
        "COMPRESS=DEFLATE",
        "PREDICTOR=2",
        "ZLEVEL=6"
      )
    )

    raster_rel_path <- gsub(
      "\\\\",
      "/",
      file.path(
        "dj_data",
        "checked_inputs",
        "shiny_preprocessed",
        "management_scenario_rasters",
        filename
      )
    )
  }

  if (scenario_id != "baseline") {
    # Retain raw absolute changes. Colour clamping happens in the app; the
    # same raster is used to reconstruct scenario abundance for area summaries.
    absolute_change_raster_27700 <- terra::rast(
      species_data |>
        transmute(
          easting,
          northing,
          absolute_change
        ),
      type = "xyz",
      crs = "EPSG:27700"
    )

    absolute_change_raster_3857 <- terra::project(
      absolute_change_raster_27700,
      "EPSG:3857",
      method = "bilinear"
    )

    absolute_change_filename <- paste0(
      safe_name(species_code),
      "__",
      safe_name(climate_id),
      "__",
      safe_name(scenario_id),
      "__absolute_change.tif"
    )

    absolute_change_raster_path <- file.path(
      absolute_change_raster_dir,
      absolute_change_filename
    )

    terra::writeRaster(
      absolute_change_raster_3857,
      absolute_change_raster_path,
      overwrite = TRUE,
      datatype = "FLT4S",
      gdal = c(
        "COMPRESS=DEFLATE",
        "PREDICTOR=3",
        "ZLEVEL=6"
      )
    )

    absolute_change_raster_rel_path <- gsub(
      "\\\\",
      "/",
      file.path(
        "dj_data",
        "checked_inputs",
        "shiny_preprocessed",
        "management_scenario_absolute_change_rasters",
        absolute_change_filename
      )
    )
  }

  species_name_value <- unname(species_names[[species_code]])
  climate_label_value <- unname(climate_labels[[climate_id]])
  scenario_label_value <- unname(scenario_labels[[scenario_id]])

  species_data |>
    summarise(
      species = species_code,
      species_name = species_name_value,
      climate_id = climate_id,
      climate_label = climate_label_value,
      scenario_id = scenario_id,
      scenario_label = scenario_label_value,
      q99_species = q99,
      display_absolute_change_limit = display_absolute_change_limit,
      baseline_q95_reference = baseline_q95_reference,
      q95_abs_scaled_change = quantile(
        abs(100 * absolute_change / baseline_q95_reference),
        0.95,
        na.rm = TRUE,
        names = FALSE
      ),
      maximum_absolute_change = max(
        abs(absolute_change),
        na.rm = TRUE
      ),
      n_tetrads = n(),
      min_prediction = min(prediction, na.rm = TRUE),
      mean_prediction = mean(prediction, na.rm = TRUE),
      median_prediction = median(prediction, na.rm = TRUE),
      q95_prediction = quantile(
        prediction,
        0.95,
        na.rm = TRUE,
        names = FALSE
      ),
      q99_prediction = quantile(
        prediction,
        0.99,
        na.rm = TRUE,
        names = FALSE
      ),
      max_prediction = max(prediction, na.rm = TRUE),
      mean_baseline_prediction =
        mean(baseline_prediction, na.rm = TRUE),
      total_prediction = sum(prediction, na.rm = TRUE),
      total_baseline_prediction =
        sum(baseline_prediction, na.rm = TRUE),
      percent_change_in_total = if_else(
        total_baseline_prediction > 0,
        100 * (
          total_prediction - total_baseline_prediction
        ) / total_baseline_prediction,
        NA_real_
      ),
      min_tetrad_percent_change = if (
        all(is.na(percent_change_from_baseline))
      ) NA_real_ else min(percent_change_from_baseline, na.rm = TRUE),
      mean_tetrad_percent_change = if (
        all(is.na(percent_change_from_baseline))
      ) NA_real_ else mean(percent_change_from_baseline, na.rm = TRUE),
      max_tetrad_percent_change = if (
        all(is.na(percent_change_from_baseline))
      ) NA_real_ else max(percent_change_from_baseline, na.rm = TRUE),
      n_percent_change_unavailable = sum(
        is.na(percent_change_from_baseline)
      )
    ) |>
    mutate(
      raster_filename = filename,
      absolute_change_raster_filename = absolute_change_filename,
      raster_rel_path = raster_rel_path,
      absolute_change_raster_rel_path =
        absolute_change_raster_rel_path
    )
}

# ------------------------------------------------------------
# 5. Second pass: composite index and rasters
# ------------------------------------------------------------

message("Second pass: writing pre-projected rasters...")

lookup_rows <- vector("list", nrow(expected_files))

for (file_index in seq_len(nrow(expected_files))) {
  climate_id_value <- expected_files$climate_id[[file_index]]
  scenario_id_value <- expected_files$scenario_id[[file_index]]
  prediction_path <- expected_files$prediction_path[[file_index]]

  message(
    "\nProcessing ",
    climate_id_value,
    " / ",
    scenario_id_value
  )

  prediction_data <- read_predictions(prediction_path)

  # Add the composite index and calculate tetrad-level percentage change
  # against this prediction file's same-climate baseline.
  map_data <- add_composite_index(prediction_data)

  species_in_file <- unique(map_data$species)

  lookup_rows[[file_index]] <- map_dfr(
    species_in_file,
    ~write_one_raster(
      data = map_data,
      species = .x,
      climate_id = climate_id_value,
      scenario_id = scenario_id_value
    )
  )

  rm(
    prediction_data,
    map_data
  )
  gc(full = TRUE)
}

raster_lookup <- bind_rows(lookup_rows) |>
  mutate(
    species_order = if_else(
      species == "COMPOSITE",
      "zzz_Composite bird index",
      species_name
    ),
    climate_order = match(climate_id, climate_ids),
    scenario_order = match(scenario_id, scenario_ids)
  ) |>
  arrange(
    species_order,
    climate_order,
    scenario_order
  ) |>
  select(
    -species_order,
    -climate_order,
    -scenario_order
  )

saveRDS(raster_lookup, lookup_rds)
write_csv(raster_lookup, lookup_csv)

write_csv(
  species_scales,
  file.path(
    preprocessed_dir,
    "management_raster_species_scales.csv"
  )
)

write_csv(
  absolute_change_scales,
  file.path(
    preprocessed_dir,
    "management_raster_absolute_change_scales.csv"
  )
)

run_info <- tibble(
  run_time = as.character(Sys.time()),
  prediction_dir = prediction_dir,
  deployment_dir = deployment_dir,
  raster_dir = raster_dir,
  absolute_change_raster_dir = absolute_change_raster_dir,
  n_baseline_abundance_rasters = sum(
    !is.na(raster_lookup$raster_rel_path)
  ),
  n_absolute_change_rasters = sum(
    !is.na(raster_lookup$absolute_change_raster_rel_path)
  ),
  n_species_or_indices =
    n_distinct(raster_lookup$species),
  n_climates = n_distinct(raster_lookup$climate_id),
  n_scenarios = n_distinct(raster_lookup$scenario_id)
)

write_csv(
  run_info,
  file.path(
    preprocessed_dir,
    "management_raster_preprocessing_run_info.csv"
  )
)

message("\n============================================================")
message("MANAGEMENT-SCENARIO RASTER PREPROCESSING COMPLETE")
message("============================================================")
message("Lookup saved to:")
message(lookup_rds)
message("Rasters saved to:")
message(raster_dir)
message("Absolute-change rasters saved to:")
message(absolute_change_raster_dir)
print(
  raster_lookup |>
    count(climate_id, scenario_id),
  n = Inf
)
