# ============================================================
# 10_predict_trees_outside_woodland_scenarios.R
#
# Predict the England trees outside woodland scenarios for the four retained
# species (Bullfinch, Redstart, Song Thrush and Tree Pipit).

# ============================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(purrr)
  library(readr)
  library(sf)
  library(tibble)
  library(mgcv)
})

options(scipen = 999)
sf::sf_use_s2(FALSE)

project_dir <- Sys.getenv("WO_DATA_DIR", "model_data")

diagnostic_dir <- file.path(
  project_dir,
  "dj_models/model_diagnostics/england_TOW_March_July"
)
selection_path <- file.path(
  diagnostic_dir,
  "nine_species_England_TOW_final_model_selection.csv"
)
prediction_surface_options <- c(
  file.path(
    project_dir,
    "dj_data/checked_inputs/March_July_climate_ssp245",
    "2km_res_combined_data_March_July_climate_corrected_complete.rds"
  ),
  file.path(
    project_dir,
    "dj_data/checked_inputs",
    "2km_res_combined_data_March_July_climate_corrected_complete.rds"
  )
)
prediction_surface_path <- prediction_surface_options[
  file.exists(prediction_surface_options)
][1]
TOW_data_path <- file.path(
  project_dir,
  "dj_data/checked_inputs/trees_outside_woodland_by_tetrad.rds"
)

output_dir <- file.path(
  project_dir,
  "dj_outputs/scenarios/england_tow_scenarios"
)
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

required_files <- c(selection_path, TOW_data_path)
if (is.na(prediction_surface_path) || any(!file.exists(required_files))) {
  missing_files <- required_files[!file.exists(required_files)]
  if (is.na(prediction_surface_path)) {
    missing_files <- c(
      missing_files,
      paste0(
        "Corrected prediction surface; tried:\n",
        paste(prediction_surface_options, collapse = "\n")
      )
    )
  }
  stop(
    "Required TOW prediction input(s) are missing:\n",
    paste(missing_files, collapse = "\n")
  )
}

retained_TOW_species <- c("BF", "RT", "ST", "TP")

selection <- read_csv(selection_path, show_col_types = FALSE) |>
  filter(.data$species_code %in% retained_TOW_species) |>
  mutate(
    selected_model_type = "with_TOW",
    selected_TOW_model_path = .data$model_with_TOW_path
  ) |>
  arrange(match(.data$species_code, retained_TOW_species))

missing_retained_species <- setdiff(
  retained_TOW_species,
  selection$species_code
)

if (length(missing_retained_species) > 0L) {
  stop(
    "The TOW model-selection table is missing retained species: ",
    paste(missing_retained_species, collapse = ", ")
  )
}

if (nrow(selection) == 0L) stop("No retained TOW species were found.")

find_england_boundary <- function() {
  boundary_dir <- file.path(project_dir, "dj_data/LNRS")
  candidates <- list.files(
    boundary_dir,
    pattern = "\\.shp$",
    full.names = TRUE,
    recursive = TRUE,
    ignore.case = TRUE
  )
  preferred <- candidates[grepl(
    "Local_Nature_Recovery_Strategy_Areas_England",
    basename(candidates),
    ignore.case = TRUE
  )]
  if (length(preferred) > 0L) return(preferred[[1]])
  if (length(candidates) == 0L) {
    stop("No England/LNRS shapefile found under: ", boundary_dir)
  }
  candidates[[1]]
}

message("Preparing the complete England prediction surface...")
prediction_surface <- readRDS(prediction_surface_path)
if (inherits(prediction_surface, "sf")) {
  prediction_surface <- st_drop_geometry(prediction_surface)
}

# Recreate the exact model-facing woodland aliases used when the March-July
# GAMs were fitted in script 06i. These are direct renamings of the original
# NatCap fields; no scenario change or unit conversion is applied here.
woodland_alias_sources <- c(
  young_low_canopy_ha = "areahtless5m",
  woodland_patch_size = "patchareamean",
  canopy_roughness = "tri"
)

for (alias_name in names(woodland_alias_sources)) {
  source_name <- unname(woodland_alias_sources[[alias_name]])
  if (!alias_name %in% names(prediction_surface)) {
    if (!source_name %in% names(prediction_surface)) {
      stop(
        "The complete prediction surface contains neither model predictor '",
        alias_name, "' nor its source field '", source_name, "'."
      )
    }
    prediction_surface[[alias_name]] <- as.numeric(
      prediction_surface[[source_name]]
    )
  }
}

TOW_data <- readRDS(TOW_data_path)
if (inherits(TOW_data, "sf")) TOW_data <- st_drop_geometry(TOW_data)
if (!all(c("tetrad_id", "tow_cover_pct") %in% names(TOW_data))) {
  stop("TOW data must contain tetrad_id and tow_cover_pct.")
}

TOW_data <- TOW_data |>
  transmute(
    tetrad_id = trimws(as.character(.data$tetrad_id)),
    tow_cover_pct = as.numeric(.data$tow_cover_pct)
  ) |>
  distinct(.data$tetrad_id, .keep_all = TRUE)

prediction_surface <- prediction_surface |>
  mutate(tetrad_id = trimws(as.character(.data$tetrad_id))) |>
  select(-any_of("tow_cover_pct")) |>
  left_join(TOW_data, by = "tetrad_id")

boundary <- st_read(find_england_boundary(), quiet = TRUE) |>
  st_transform(27700)
prediction_points <- prediction_surface |>
  filter(is.finite(.data$easting), is.finite(.data$northing)) |>
  st_as_sf(coords = c("easting", "northing"), crs = 27700, remove = FALSE)
in_england <- lengths(st_intersects(
  prediction_points,
  boundary,
  sparse = TRUE
)) > 0

n_complete_england_surface <- sum(in_england)
n_england_with_TOW <- sum(
  in_england & is.finite(prediction_points$tow_cover_pct)
)
TOW_surface_coverage_percent <-
  100 * n_england_with_TOW / n_complete_england_surface

england_data <- prediction_points[in_england, ] |>
  st_drop_geometry() |>
  filter(is.finite(.data$tow_cover_pct)) |>
  distinct(.data$tetrad_id, .keep_all = TRUE)

message(
  "Complete England prediction tetrads with TOW data: ",
  format(nrow(england_data), big.mark = ","),
  " of ", format(n_complete_england_surface, big.mark = ","),
  " (", round(TOW_surface_coverage_percent, 2), "%)"
)

if (nrow(england_data) <= 26631L) {
  stop(
    "The supposedly complete England prediction surface contains only ",
    nrow(england_data),
    " tetrads. Do not create another training-data-limited map."
  )
}

if (TOW_surface_coverage_percent < 95) {
  stop(
    "TOW data cover only ",
    round(TOW_surface_coverage_percent, 2),
    "% of the complete England tetrad surface. Inspect the TOW join before ",
    "creating maps; otherwise the app will contain transparent holes."
  )
}

required_columns <- c(
  "tetrad_id", "easting", "northing", "tow_cover_pct",
  "Broadleaved", "Conifer", "temp_21", "precip_21", "temp_61", "precip_61"
)
missing_columns <- setdiff(required_columns, names(england_data))
if (length(missing_columns) > 0L) {
  stop("England data are missing: ", paste(missing_columns, collapse = ", "))
}

get_gam <- function(x, path) {
  if (inherits(x, c("gam", "bam"))) return(x)
  if (is.list(x)) {
    for (nm in intersect(
      c("model", "gam", "bam", "fit", "fitted_model", "selected_model"),
      names(x)
    )) {
      if (inherits(x[[nm]], c("gam", "bam"))) return(x[[nm]])
    }
  }
  stop("No GAM/BAM object found in: ", path)
}

# Land-cover fields are hectares in a 400 ha tetrad. Dividing hectares by
# four expresses conventional woodland cover as a percentage of the tetrad.
england_data <- england_data |>
  mutate(
    baseline_TOW_cover_pct = pmax(0, pmin(100, as.numeric(.data$tow_cover_pct))),
    conventional_woodland_cover_pct = pmax(
      0,
      pmin(100, (as.numeric(.data$Broadleaved) + as.numeric(.data$Conifer)) / 4)
    ),
    maximum_TOW_increment_pct = pmax(
      0,
      pmin(5, 100 - .data$conventional_woodland_cover_pct -
        .data$baseline_TOW_cover_pct)
    )
  )

low_woodland_threshold <- quantile(
  england_data$conventional_woodland_cover_pct,
  probs = 1 / 3,
  na.rm = TRUE,
  names = FALSE
)

scenario_register <- tribble(
  ~climate_id, ~scenario_short, ~scenario_label,
  "current", "no_TOW_change", "Current climate baseline",
  "current", "uniform_plus_5pct", "Widespread trees outside woodland expansion",
  "current", "targeted_minimum_5pct", "Targeted trees outside woodland expansion",
  "future_2061_2080", "no_TOW_change", "2061-2080 climate baseline",
  "future_2061_2080", "uniform_plus_5pct", "Widespread trees outside woodland expansion",
  "future_2061_2080", "targeted_minimum_5pct", "Targeted trees outside woodland expansion"
) |>
  mutate(scenario = paste(.data$climate_id, .data$scenario_short, sep = "__"))

make_scenario_data <- function(climate_id, scenario_short) {
  out <- england_data

  if (climate_id == "future_2061_2080") {
    out <- out |>
      mutate(temp_21 = .data$temp_61, precip_21 = .data$precip_61)
  }

  increment <- switch(
    scenario_short,
    no_TOW_change = rep(0, nrow(out)),
    uniform_plus_5pct = out$maximum_TOW_increment_pct,
    targeted_minimum_5pct = ifelse(
      out$conventional_woodland_cover_pct <= low_woodland_threshold,
      out$maximum_TOW_increment_pct,
      0
    ),
    stop("Unknown TOW scenario: ", scenario_short)
  )

  out |>
    mutate(
      TOW_increment_pct = as.numeric(increment),
      scenario_TOW_cover_pct = .data$baseline_TOW_cover_pct +
        .data$TOW_increment_pct,
      tow_cover_pct = .data$scenario_TOW_cover_pct,
      additional_TOW_ha = 4 * .data$TOW_increment_pct
    )
}

prediction_results <- list()
metadata_results <- list()
prediction_coverage_results <- list()

for (scenario_index in seq_len(nrow(scenario_register))) {
  climate_id <- scenario_register$climate_id[[scenario_index]]
  scenario_short <- scenario_register$scenario_short[[scenario_index]]
  scenario_id <- scenario_register$scenario[[scenario_index]]
  scenario_label <- scenario_register$scenario_label[[scenario_index]]
  message("\nPredicting ", scenario_id)

  newdata <- make_scenario_data(climate_id, scenario_short)
  species_predictions <- list()

  for (i in seq_len(nrow(selection))) {
    species <- selection$species_code[[i]]
    species_name <- selection$species_name[[i]]
    model_path <- selection$selected_TOW_model_path[[i]]
    if (!file.exists(model_path)) stop("Selected TOW model is missing: ", model_path)
    model <- get_gam(readRDS(model_path), model_path)

    model_predictors <- setdiff(all.vars(formula(model)), species)
    missing_predictors <- setdiff(model_predictors, names(newdata))
    if (length(missing_predictors) > 0L) {
      stop(species, " prediction data are missing: ",
        paste(missing_predictors, collapse = ", "))
    }

    valid_by_predictor <- lapply(model_predictors, function(variable_name) {
      values <- newdata[[variable_name]]
      if (is.numeric(values) || is.integer(values)) {
        is.finite(values)
      } else {
        !is.na(values)
      }
    })
    names(valid_by_predictor) <- model_predictors
    valid_prediction_row <- Reduce(`&`, valid_by_predictor)

    invalid_predictor_counts <- tibble(
      species = species,
      species_name = species_name,
      scenario = scenario_id,
      predictor = model_predictors,
      n_invalid = vapply(
        valid_by_predictor,
        function(x) sum(!x),
        integer(1)
      )
    ) |>
      filter(.data$n_invalid > 0L) |>
      arrange(desc(.data$n_invalid), .data$predictor)

    n_prediction_rows <- sum(valid_prediction_row)
    n_omitted_rows <- sum(!valid_prediction_row)
    coverage_percent <- 100 * n_prediction_rows / nrow(newdata)

    prediction_coverage_results[[paste(species, scenario_id, sep = "__")]] <-
      tibble(
        species = species,
        species_name = species_name,
        scenario = scenario_id,
        n_England_surface_tetrads = nrow(newdata),
        n_predicted_tetrads = n_prediction_rows,
        n_omitted_incomplete_tetrads = n_omitted_rows,
        prediction_coverage_percent = coverage_percent
      )

    if (n_omitted_rows > 0L) {
      message(
        "  ", species, ": omitting ", n_omitted_rows,
        " incomplete tetrads; prediction coverage = ",
        round(coverage_percent, 2), "%"
      )
      write_csv(
        invalid_predictor_counts,
        file.path(
          output_dir,
          paste0(
            "incomplete_predictors_", species, "__", scenario_id, ".csv"
          )
        )
      )
    }

    if (coverage_percent < 95) {
      stop(
        species, " has valid values for only ",
        round(coverage_percent, 2),
        "% of the complete England prediction surface in ", scenario_id,
        ". Inspect the written incomplete-predictor CSV before preprocessing."
      )
    }

    prediction_data <- newdata[valid_prediction_row, , drop = FALSE]
    predicted <- pmax(as.numeric(predict(
      model,
      newdata = prediction_data,
      type = "response"
    )), 0)
    if (any(!is.finite(predicted))) {
      stop(
        species, " generated non-finite predictions even after incomplete ",
        "predictor rows were removed for ", scenario_id
      )
    }

    species_predictions[[species]] <- tibble(
      tetrad_id = as.character(prediction_data$tetrad_id),
      easting = as.numeric(prediction_data$easting),
      northing = as.numeric(prediction_data$northing),
      species = species,
      species_name = species_name,
      scenario = scenario_id,
      scenario_label = scenario_label,
      predicted_abundance = predicted,
      baseline_TOW_cover_pct = prediction_data$baseline_TOW_cover_pct,
      scenario_TOW_cover_pct = prediction_data$scenario_TOW_cover_pct,
      TOW_increment_pct = prediction_data$TOW_increment_pct,
      additional_TOW_ha = prediction_data$additional_TOW_ha
    )
    rm(model, predicted)
    gc(full = TRUE)
  }

  prediction_results[[scenario_id]] <- bind_rows(species_predictions)
  metadata_results[[scenario_id]] <- tibble(
    scenario = scenario_id,
    scenario_label = scenario_label,
    climate_id = climate_id,
    n_tetrads = nrow(newdata),
    n_tetrads_changed = sum(newdata$TOW_increment_pct > 0),
    total_additional_TOW_ha = sum(newdata$additional_TOW_ha),
    low_conventional_woodland_threshold_percent = low_woodland_threshold
  )
  rm(newdata, species_predictions)
  gc(full = TRUE)
}

predictions <- bind_rows(prediction_results)

baselines <- predictions |>
  filter(grepl("__no_TOW_change$", .data$scenario)) |>
  mutate(
    climate_id = sub("__no_TOW_change$", "", .data$scenario)
  ) |>
  select(
    .data$tetrad_id,
    .data$species,
    .data$climate_id,
    baseline_prediction = .data$predicted_abundance
  )

predictions <- predictions |>
  mutate(climate_id = sub("__.*$", "", .data$scenario)) |>
  left_join(
    baselines,
    by = c("tetrad_id", "species", "climate_id")
  )

if (any(!is.finite(predictions$baseline_prediction))) {
  stop("At least one TOW prediction lacks its matching-climate baseline.")
}

species_summary <- predictions |>
  group_by(
    .data$species,
    .data$species_name,
    .data$scenario,
    .data$scenario_label
  ) |>
  summarise(
    n_tetrads = n(),
    selected_model_type = "with_TOW",
    total_prediction = sum(.data$predicted_abundance),
    total_baseline_prediction = sum(.data$baseline_prediction),
    percent_change_in_total = if (
      first(sum(.data$baseline_prediction)) > 0
    ) {
      100 * (sum(.data$predicted_abundance) -
        sum(.data$baseline_prediction)) / sum(.data$baseline_prediction)
    } else NA_real_,
    .groups = "drop"
  ) |>
  mutate(
    percentage_change_in_mean = .data$percent_change_in_total
  )

saveRDS(
  predictions,
  file.path(output_dir, "england_TOW_scenario_predictions_long.rds"),
  compress = FALSE
)
write_csv(
  species_summary,
  file.path(output_dir, "england_TOW_scenario_species_summary.csv")
)
write_csv(
  bind_rows(metadata_results),
  file.path(output_dir, "england_TOW_scenario_metadata.csv")
)
write_csv(
  bind_rows(prediction_coverage_results),
  file.path(output_dir, "england_TOW_prediction_surface_coverage.csv")
)

cat("\nEngland March-July TOW predictions complete.\n")
cat("Species retained on TOW page: ",
  paste(selection$species_name, collapse = ", "), "\n", sep = "")
print(as.data.frame(species_summary), row.names = FALSE)
