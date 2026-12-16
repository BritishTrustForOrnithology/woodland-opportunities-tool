# ============================================================
# 03_preprocess_TOW_rasters_for_shiny.R
#
# One-off preprocessing for the England Trees Outside Woodland
# Shiny tab. Creates one pre-projected GeoTIFF per species x
# scenario, an absolute-change GeoTIFF for each intervention, and a compact
# lookup table used by the app. Change is always calculated against the
# no-change baseline for the same climate period.
# ============================================================

library(dplyr)
library(readr)
library(terra)
library(sf)

project_root <- Sys.getenv("WO_DATA_DIR", "model_data")
shiny_app_dir <- file.path(project_root, "shiny app")

tow_output_dir <- file.path(
  project_root,
  "dj_outputs",
  "scenarios",
  "england_tow_scenarios"
)

predictions_path <- file.path(
  tow_output_dir,
  "england_TOW_scenario_predictions_long.rds"
)

species_summary_path <- file.path(
  tow_output_dir,
  "england_TOW_scenario_species_summary.csv"
)

scenario_metadata_path <- file.path(
  tow_output_dir,
  "england_TOW_scenario_metadata.csv"
)

preprocessed_dir <- file.path(
  shiny_app_dir,
  "dj_data",
  "checked_inputs",
  "shiny_preprocessed"
)

raster_dir <- file.path(preprocessed_dir, "tow_rasters")
absolute_change_raster_dir <- file.path(
  preprocessed_dir,
  "tow_absolute_change_rasters"
)
lookup_path <- file.path(preprocessed_dir, "tow_raster_lookup.rds")

dir.create(raster_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(
  absolute_change_raster_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

old_absolute_change_rasters <- list.files(
  absolute_change_raster_dir,
  pattern = "\\.tif$",
  full.names = TRUE
)

if (length(old_absolute_change_rasters) > 0) {
  unlink(old_absolute_change_rasters)
}

required_inputs <- c(
  predictions_path,
  species_summary_path,
  scenario_metadata_path
)

if (any(!file.exists(required_inputs))) {
  stop(
    "Missing TOW scenario outputs:\n",
    paste(required_inputs[!file.exists(required_inputs)], collapse = "\n")
  )
}

message("Reading England TOW scenario predictions...")

predictions <- readRDS(predictions_path)

if (inherits(predictions, "sf")) {
  predictions <- sf::st_drop_geometry(predictions)
}

required_prediction_cols <- c(
  "tetrad_id",
  "easting",
  "northing",
  "species",
  "species_name",
  "scenario",
  "scenario_label",
  "predicted_abundance",
  "baseline_prediction",
  "baseline_TOW_cover_pct",
  "scenario_TOW_cover_pct",
  "TOW_increment_pct",
  "additional_TOW_ha"
)

missing_prediction_cols <- setdiff(
  required_prediction_cols,
  names(predictions)
)

if (length(missing_prediction_cols) > 0) {
  stop(
    "TOW prediction data are missing columns: ",
    paste(missing_prediction_cols, collapse = ", ")
  )
}

predictions <- predictions |>
  select(all_of(required_prediction_cols)) |>
  mutate(
    easting = as.numeric(easting),
    northing = as.numeric(northing),
    predicted_abundance = pmax(as.numeric(predicted_abundance), 0),
    baseline_prediction = pmax(as.numeric(baseline_prediction), 0),
    climate_id = if_else(
      grepl("^future_2061_2080__", scenario),
      "future_2061_2080",
      "current"
    ),
    absolute_change_from_baseline =
      predicted_abundance - baseline_prediction,
    percent_change_from_baseline = if_else(
      is.finite(baseline_prediction) & baseline_prediction > 0,
      100 * (
        predicted_abundance - baseline_prediction
      ) / baseline_prediction,
      NA_real_
    )
  ) |>
  filter(
    !is.na(easting),
    !is.na(northing),
    !is.na(predicted_abundance)
  )

species_summary <- readr::read_csv(
  species_summary_path,
  show_col_types = FALSE
)

# Current script 10d retains only species for which the selected England model
# includes TOW. Its percentage change in total is identical to percentage
# change in mean because every scenario contains the same set of tetrads.
if (!"selected_model_type" %in% names(species_summary)) {
  species_summary$selected_model_type <- "with_TOW"
}
if (!"percentage_change_in_mean" %in% names(species_summary)) {
  if ("percent_change_in_total" %in% names(species_summary)) {
    species_summary$percentage_change_in_mean <-
      species_summary$percent_change_in_total
  } else if (all(c(
    "total_prediction", "total_baseline_prediction"
  ) %in% names(species_summary))) {
    species_summary$percentage_change_in_mean <- ifelse(
      species_summary$total_baseline_prediction > 0,
      100 * (
        species_summary$total_prediction -
          species_summary$total_baseline_prediction
      ) / species_summary$total_baseline_prediction,
      NA_real_
    )
  } else {
    stop(
      "The TOW species summary cannot supply percentage_change_in_mean."
    )
  }
}

scenario_metadata <- readr::read_csv(
  scenario_metadata_path,
  show_col_types = FALSE
)

# Retain abundance-scale metadata for lookup summaries.
species_scales <- predictions |>
  group_by(species) |>
  summarise(
    q99_species = quantile(predicted_abundance, 0.99, na.rm = TRUE),
    max_species = max(predicted_abundance, na.rm = TRUE),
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

# Reference abundance used only to scale map colours. It is the 95th
# percentile of the same-climate baseline predictions for each species.
baseline_reference_scales <- predictions |>
  filter(grepl("__no_TOW_change$", scenario)) |>
  group_by(species, climate_id) |>
  summarise(
    baseline_q95_reference = quantile(
      baseline_prediction,
      0.95,
      na.rm = TRUE,
      names = FALSE
    ),
    baseline_max_reference = max(baseline_prediction, na.rm = TRUE),
    .groups = "drop"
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

# Use one symmetric absolute-change colour limit for each species x climate.
# This makes widespread and targeted intervention maps directly comparable,
# while the robust 95th-percentile limit prevents a small number of extreme
# tetrads from stretching the display.
absolute_change_scales <- predictions |>
  filter(!grepl("__no_TOW_change$", scenario)) |>
  mutate(
    climate_id = if_else(
      grepl("^future_2061_2080__", scenario),
      "future_2061_2080",
      "current"
    )
  ) |>
  group_by(species, climate_id) |>
  summarise(
    display_absolute_change_limit = quantile(
      abs(absolute_change_from_baseline),
      0.95,
      na.rm = TRUE,
      names = FALSE
    ),
    max_absolute_change = max(
      abs(absolute_change_from_baseline),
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

layer_grid <- predictions |>
  distinct(species, species_name, scenario, scenario_label) |>
  arrange(species_name, scenario)

lookup_rows <- vector("list", nrow(layer_grid))

for (i in seq_len(nrow(layer_grid))) {
  species_code <- layer_grid$species[[i]]
  species_name_text <- layer_grid$species_name[[i]]
  scenario_id <- layer_grid$scenario[[i]]
  scenario_label_text <- layer_grid$scenario_label[[i]]

  message(
    "[", i, "/", nrow(layer_grid), "] ",
    species_name_text, " — ", scenario_label_text
  )

  x <- predictions |>
    filter(
      species == .env$species_code,
      scenario == .env$scenario_id
    )

  q99 <- species_scales |>
    filter(species == .env$species_code) |>
    pull(q99_species)

  climate_id_value <- if (
    grepl("^future_2061_2080__", scenario_id)
  ) {
    "future_2061_2080"
  } else {
    "current"
  }

  baseline_q95_reference <- baseline_reference_scales |>
    filter(
      species == .env$species_code,
      climate_id == .env$climate_id_value
    ) |>
    pull(baseline_q95_reference)

  if (
    length(baseline_q95_reference) != 1 ||
      !is.finite(baseline_q95_reference) ||
      baseline_q95_reference <= 0
  ) {
    stop(
      "No valid baseline abundance reference for ",
      species_code, " / ", climate_id_value
    )
  }

  display_absolute_change_limit <- absolute_change_scales |>
    filter(
      species == .env$species_code,
      climate_id == .env$climate_id_value
    ) |>
    pull(display_absolute_change_limit)

  if (
    length(display_absolute_change_limit) != 1 ||
      !is.finite(display_absolute_change_limit) ||
      display_absolute_change_limit <= 0
  ) {
    display_absolute_change_limit <- 1
  }

  is_baseline_scenario <- grepl("__no_TOW_change$", scenario_id)
  raster_filename <- NA_character_
  raster_rel_path <- NA_character_
  absolute_change_raster_filename <- NA_character_
  absolute_change_raster_rel_path <- NA_character_

  # Only the two same-climate baseline abundance rasters are required by the
  # app. Scenario abundance is reconstructed when an area is analysed.
  if (is_baseline_scenario) {
    raster_bng <- terra::rast(
      x |>
        transmute(
          easting,
          northing,
          predicted_abundance
        ),
      type = "xyz",
      crs = "EPSG:27700"
    )

    raster_web <- terra::project(
      raster_bng,
      "EPSG:3857",
      method = "near"
    )

    raster_filename <- paste0(
      "TOW_",
      species_code,
      "__",
      scenario_id,
      ".tif"
    )

    terra::writeRaster(
      raster_web,
      file.path(raster_dir, raster_filename),
      overwrite = TRUE,
      datatype = "FLT4S",
      gdal = c("COMPRESS=DEFLATE", "PREDICTOR=3", "ZLEVEL=6")
    )

    raster_rel_path <- file.path(
      "dj_data",
      "checked_inputs",
      "shiny_preprocessed",
      "tow_rasters",
      raster_filename
    )
  }

  if (!is_baseline_scenario) {
    # Retain raw absolute changes. The same raster is used for display and to
    # reconstruct scenario abundance in area summaries.
    absolute_change_raster_bng <- terra::rast(
      x |>
        transmute(
          easting,
          northing,
          absolute_change_from_baseline
        ),
      type = "xyz",
      crs = "EPSG:27700"
    )

    absolute_change_raster_web <- terra::project(
      absolute_change_raster_bng,
      "EPSG:3857",
      method = "near"
    )

    absolute_change_raster_filename <- paste0(
      "TOW_absolute_change_",
      species_code,
      "__",
      scenario_id,
      ".tif"
    )

    absolute_change_raster_path <- file.path(
      absolute_change_raster_dir,
      absolute_change_raster_filename
    )

    terra::writeRaster(
      absolute_change_raster_web,
      absolute_change_raster_path,
      overwrite = TRUE,
      datatype = "FLT4S",
      gdal = c("COMPRESS=DEFLATE", "PREDICTOR=3", "ZLEVEL=6")
    )

    absolute_change_raster_rel_path <- file.path(
      "dj_data",
      "checked_inputs",
      "shiny_preprocessed",
      "tow_absolute_change_rasters",
      absolute_change_raster_filename
    )
  }

  summary_row <- species_summary |>
    filter(
      species == .env$species_code,
      scenario == .env$scenario_id
    ) |>
    slice(1)

  metadata_row <- scenario_metadata |>
    filter(scenario == .env$scenario_id) |>
    slice(1)

  lookup_rows[[i]] <- tibble::tibble(
    species = species_code,
    species_name = species_name_text,
    scenario_id = scenario_id,
    scenario_label = scenario_label_text,
    q99_species = q99,
    display_absolute_change_limit = display_absolute_change_limit,
    baseline_q95_reference = baseline_q95_reference,
    q95_abs_scaled_change = quantile(
      abs(100 * x$absolute_change_from_baseline / baseline_q95_reference),
      0.95,
      na.rm = TRUE,
      names = FALSE
    ),
    maximum_absolute_change = max(
      abs(x$absolute_change_from_baseline),
      na.rm = TRUE
    ),
    raster_rel_path = raster_rel_path,
    absolute_change_raster_rel_path = absolute_change_raster_rel_path,
    n_tetrads = nrow(x),
    min_prediction = min(x$predicted_abundance, na.rm = TRUE),
    mean_prediction = mean(x$predicted_abundance, na.rm = TRUE),
    median_prediction = median(x$predicted_abundance, na.rm = TRUE),
    q95_prediction = quantile(x$predicted_abundance, 0.95, na.rm = TRUE),
    q99_prediction = quantile(x$predicted_abundance, 0.99, na.rm = TRUE),
    max_prediction = max(x$predicted_abundance, na.rm = TRUE),
    min_percent_change = if (
      all(is.na(x$percent_change_from_baseline))
    ) NA_real_ else min(x$percent_change_from_baseline, na.rm = TRUE),
    mean_percent_change = if (
      all(is.na(x$percent_change_from_baseline))
    ) NA_real_ else mean(x$percent_change_from_baseline, na.rm = TRUE),
    max_percent_change = if (
      all(is.na(x$percent_change_from_baseline))
    ) NA_real_ else max(x$percent_change_from_baseline, na.rm = TRUE),
    n_percent_change_unavailable = sum(
      is.na(x$percent_change_from_baseline)
    ),
    selected_model_type = summary_row$selected_model_type[[1]],
    percentage_change_in_mean = summary_row$percentage_change_in_mean[[1]],
    n_tetrads_changed = metadata_row$n_tetrads_changed[[1]],
    total_additional_TOW_ha = metadata_row$total_additional_TOW_ha[[1]]
  )

  rm(x)
  if (exists("raster_bng")) {
    rm(raster_bng, raster_web)
  }
  if (exists("absolute_change_raster_bng")) {
    rm(absolute_change_raster_bng, absolute_change_raster_web)
  }
  gc(full = TRUE)
}

tow_raster_lookup <- bind_rows(lookup_rows)
saveRDS(tow_raster_lookup, lookup_path, compress = "xz")

# ============================================================
# Area-level TOW habitat and bird summaries for England LNRS
# ============================================================

strategic_areas_path <- file.path(
  preprocessed_dir,
  "strategic_areas_display_4326.rds"
)

strategic_areas_extraction_path <- file.path(
  preprocessed_dir,
  "strategic_areas_extraction_3857.rds"
)

if (!file.exists(strategic_areas_path)) {
  stop(
    "Cannot create area TOW summaries because this file is missing: ",
    strategic_areas_path,
    "\nRun the strategic-area preprocessing script first."
  )
}

strategic_areas <- readRDS(strategic_areas_path)

if (!inherits(strategic_areas, "sf")) {
  stop("strategic_areas_display_4326.rds is not an sf object.")
}

# Store an extraction-ready copy so the live app does not repeatedly repair
# and reproject these complex strategic-area boundaries.
strategic_areas_extraction_3857 <- strategic_areas |>
  sf::st_make_valid() |>
  sf::st_transform(3857) |>
  sf::st_make_valid()

saveRDS(
  strategic_areas_extraction_3857,
  strategic_areas_extraction_path,
  compress = FALSE
)

england_areas <- strategic_areas |>
  filter(.area_framework == "England LNRS") |>
  select(.lnrs_id, .lnrs_name, .area_framework, .lnrs_area_km2) |>
  sf::st_transform(27700)

tow_points <- predictions |>
  distinct(tetrad_id, easting, northing) |>
  sf::st_as_sf(
    coords = c("easting", "northing"),
    crs = 27700,
    remove = FALSE
  )

message("Assigning England TOW tetrads to LNRS areas...")

tow_cell_area_lookup <- sf::st_join(
  tow_points,
  england_areas,
  join = sf::st_intersects,
  left = FALSE
) |>
  sf::st_drop_geometry() |>
  arrange(tetrad_id, .lnrs_id) |>
  group_by(tetrad_id) |>
  slice(1) |>
  ungroup() |>
  select(
    tetrad_id,
    .lnrs_id,
    .lnrs_name,
    .area_framework,
    .lnrs_area_km2
  )

tow_area_habitat_summary <- predictions |>
  select(
    tetrad_id,
    scenario,
    scenario_label,
    baseline_TOW_cover_pct,
    scenario_TOW_cover_pct,
    TOW_increment_pct,
    additional_TOW_ha
  ) |>
  distinct() |>
  inner_join(tow_cell_area_lookup, by = "tetrad_id") |>
  group_by(
    .lnrs_id,
    .lnrs_name,
    .area_framework,
    .lnrs_area_km2,
    scenario,
    scenario_label
  ) |>
  summarise(
    n_tetrads = n(),
    n_tetrads_changed = sum(TOW_increment_pct > 0, na.rm = TRUE),
    baseline_mean_TOW_cover_pct = mean(
      baseline_TOW_cover_pct,
      na.rm = TRUE
    ),
    scenario_mean_TOW_cover_pct = mean(
      scenario_TOW_cover_pct,
      na.rm = TRUE
    ),
    baseline_total_TOW_ha = sum(
      baseline_TOW_cover_pct * 4,
      na.rm = TRUE
    ),
    scenario_total_TOW_ha = sum(
      scenario_TOW_cover_pct * 4,
      na.rm = TRUE
    ),
    additional_TOW_ha = sum(additional_TOW_ha, na.rm = TRUE),
    .groups = "drop"
  )

tow_area_bird_summary <- predictions |>
  select(
    tetrad_id,
    species,
    species_name,
    scenario,
    scenario_label,
    baseline_prediction,
    predicted_abundance
  ) |>
  inner_join(tow_cell_area_lookup, by = "tetrad_id") |>
  group_by(
    .lnrs_id,
    .lnrs_name,
    .area_framework,
    .lnrs_area_km2,
    species,
    species_name,
    scenario,
    scenario_label
  ) |>
  summarise(
    baseline_mean = mean(baseline_prediction, na.rm = TRUE),
    scenario_mean = mean(predicted_abundance, na.rm = TRUE),
    mean_pct_change = if_else(
      is.finite(baseline_mean) & baseline_mean > 0,
      100 * (scenario_mean - baseline_mean) / baseline_mean,
      NA_real_
    ),
    .groups = "drop"
  )

saveRDS(
  tow_area_habitat_summary,
  file.path(preprocessed_dir, "strategic_area_tow_habitat_summary.rds")
)

saveRDS(
  tow_area_bird_summary,
  file.path(preprocessed_dir, "strategic_area_tow_bird_summary.rds")
)

readr::write_csv(
  tow_area_habitat_summary,
  file.path(preprocessed_dir, "strategic_area_tow_habitat_summary.csv")
)

readr::write_csv(
  tow_area_bird_summary,
  file.path(preprocessed_dir, "strategic_area_tow_bird_summary.csv")
)

message("\nTOW raster preprocessing complete.")
message("Lookup: ", lookup_path)
message("Rasters: ", raster_dir)
message("Absolute-change rasters: ", absolute_change_raster_dir)
message("Strategic extraction geometry: ", strategic_areas_extraction_path)
message(
  "Files created: ",
  sum(!is.na(tow_raster_lookup$raster_rel_path)),
  " baseline abundance GeoTIFFs and ",
  sum(!is.na(tow_raster_lookup$absolute_change_raster_rel_path)),
  " absolute-change GeoTIFFs"
)
message("Area-level TOW habitat and bird summaries also saved.")
