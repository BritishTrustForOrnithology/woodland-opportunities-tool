# R/01_setup_data.R
# Loaded automatically by Shiny (files in R/ run in alphabetical order
# before app.R). Packages, settings, and loading and validation of all lookups and rasters.

library(shiny)
library(bslib)
library(leaflet)
library(leaflet.extras)
library(sf)
library(dplyr)
library(readr)
library(htmltools)
library(terra)
library(purrr)
library(jsonlite)
library(ggplot2)


# Public-app safeguards. These values are kept together so they can be
# reviewed and adjusted after load testing.
max_prediction_combinations <- 30L
max_user_polygon_area_km2 <- 2000
calculation_timeout_seconds <- 120

# R raises time-limit and memory failures as plain errors with no specific
# condition class, so their message text is the only way to recognise them.
calculation_error_message <- function(error, calculation_name) {
  detail <- conditionMessage(error)

  if (
    grepl(
      "elapsed time limit|reached elapsed time limit|cannot allocate|out of memory",
      detail,
      ignore.case = TRUE
    )
  ) {
    return(
      paste0(
        calculation_name,
        " exceeded the available processing time or memory. ",
        "Select fewer species or scenarios, or use a smaller area, and try again."
      )
    )
  }

  paste0(calculation_name, " failed: ", detail)
}

# Tell the user when a prediction request has an empty selection, rather than
# letting req() stop the calculation silently.
prediction_selections_complete <- function(selections) {
  if (all(lengths(selections) > 0)) {
    return(TRUE)
  }

  showNotification(
    "Select at least one species, climate period and scenario.",
    type = "warning"
  )
  FALSE
}

set_prediction_button_disabled <- function(
  session,
  button_id,
  disabled
) {
  session$sendCustomMessage(
    "set_prediction_button_disabled",
    list(
      id = button_id,
      disabled = isTRUE(disabled)
    )
  )
}

# ============================================================
# Woodland Opportunities Shiny app
#
# Notes:
# - Strategic-area layers and summaries are preprocessed outside Shiny.
# ============================================================

# ----------------------------
# 1. Project paths and species-name lookup
# ----------------------------

# The deployed app directory is the only project root. This keeps the bundle
# portable and prevents a local copy from silently reading data elsewhere.
required_raster_lookup_rel_path <- file.path(
  "data",
  "lookups",
  "management_raster_lookup.rds"
)

project_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)

if (!file.exists(file.path(project_dir, required_raster_lookup_rel_path))) {
  stop(
    "The deployment package is incomplete or the app was not started from ",
    "its top-level folder. Missing required file:\n",
    required_raster_lookup_rel_path
  )
}

message("Using project_dir: ", project_dir)

bto_app_title <- tags$div(
  class = "bto-app-brand",
  role = "button",
  tabindex = "0",
  title = "Go to About",
  onclick = paste0(
    "event.preventDefault(); event.stopPropagation();",
    "var aboutTab=document.querySelector(",
    "'#woodland_tabs .nav-link[data-value=\"About\"]');",
    "if(aboutTab){aboutTab.click();}"
  ),
  onkeydown = paste0(
    "if(event.key==='Enter'||event.key===' '){",
    "event.preventDefault(); this.click();}"
  ),
  tags$a(
    href = "https://www.bto.org/",
    target = "_blank",
    onclick = "event.stopPropagation();",
    tags$img(
      src = "logo-bw.png",
      alt = "British Trust for Ornithology"
    )
  ),
  tags$span(
    class = "bto-brand-copy",
    tags$span(class = "bto-brand-title", "Woodland Opportunities"),
    tags$span(
      class = "bto-brand-subtitle",
      "A practical tool to inform tree planting and woodland creation"
    )
  )
)

species_name_lookup <- c(
  BF = "Bullfinch",
  SF = "Spotted Flycatcher",
  RT = "Redstart",
  MT = "Mistle Thrush",
  ST = "Song Thrush",
  WO = "Wood Warbler",
  WW = "Willow Warbler",
  GW = "Garden Warbler",
  TP = "Tree Pipit",
  COMPOSITE = "Declining woodland bird index",
  SHRUB_INDEX = "Shrub-favouring bird index",
  MATURE_INDEX = "Mature woodland bird index"
)

# Keep the established internal index codes but always show the agreed names.
species_name_lookup[c("COMPOSITE", "SHRUB_INDEX", "MATURE_INDEX")] <- c(
  "Declining woodland bird index",
  "Shrub-favouring bird index",
  "Mature woodland bird index"
)

absolute_change_legend_title <- function(species_name) {
  wrap_legend_title(
    paste0(species_name, ": change relative to typical high abundance (%)")
  )
}

# Preserve the fixed numeric scale while making small and moderate changes
# more visible. A power below 1 moves colours away from white sooner without
# changing zero, the sign of the change, or the +/-50% endpoints.
emphasise_scaled_change <- function(values, limit, power = 0.7) {
  clamped_values <- pmin(pmax(values, -limit), limit)

  sign(clamped_values) * limit *
    (abs(clamped_values) / limit)^power
}

# Simple UK map bounds for Leaflet display.
uk_bounds <- list(
  xmin = -8.9,
  xmax = 2.3,
  ymin = 49.7,
  ymax = 61.0
)

app_basemap_groups <- c("Satellite", "OpenStreetMap")

add_app_basemaps <- function(map, default = "Satellite") {
  map <- map |>
    addProviderTiles(
      providers$OpenStreetMap.Mapnik,
      group = "OpenStreetMap"
    ) |>
    addProviderTiles(
      providers$Esri.WorldImagery,
      group = "Satellite"
    )

  if (identical(default, "OpenStreetMap")) {
    map |> hideGroup("Satellite")
  } else {
    map |> hideGroup("OpenStreetMap")
  }
}

# Fixed strategic-area polygon opacity.
lnrs_fill_opacity <- 0.6

data_dir <- file.path(project_dir, "data")
lookup_dir <- file.path(data_dir, "lookups")
strategic_dir <- file.path(data_dir, "strategic")

# Tetrad-level climate analogue counts (script 36): how many 2021-2040 tetrads
# share each tetrad's projected 2061-2080 March-July climate. Used for the
# climate novelty columns in the area downloads.
climate_novelty_tetrads <- readRDS(
  file.path(lookup_dir, "climate_novelty_tetrads.rds")
)
climate_novelty_points <- sf::st_as_sf(
  climate_novelty_tetrads,
  coords = c("easting", "northing"),
  crs = 27700
)

# ----------------------------
# 1b. Curlew and all-wader comparison layers
# ----------------------------

wader_comparison_lookup_path <- file.path(
  lookup_dir,
  "wader_comparison_lookup.rds"
)

if (!file.exists(wader_comparison_lookup_path)) {
  stop(
    "Cannot find wader comparison lookup file: ",
    wader_comparison_lookup_path,
    "\nThe deployment package is incomplete."
  )
}

wader_comparison_lookup <- readRDS(wader_comparison_lookup_path)
wader_comparison_required_columns <- c(
  "layer_id", "layer_label", "legend_title", "raster_rel_path"
)
wader_comparison_missing_columns <- setdiff(
  wader_comparison_required_columns,
  names(wader_comparison_lookup)
)

if (length(wader_comparison_missing_columns) > 0) {
  stop(
    "Wader comparison lookup is missing required columns: ",
    paste(wader_comparison_missing_columns, collapse = ", ")
  )
}

wader_comparison_lookup <- wader_comparison_lookup |>
  mutate(
    raster_path = normalizePath(
      file.path(project_dir, raster_rel_path),
      winslash = "/",
      mustWork = FALSE
    )
  )

missing_wader_comparison_rasters <- wader_comparison_lookup$raster_path[
  !file.exists(wader_comparison_lookup$raster_path)
]

required_wader_layer_ids <- c(
  "curlew_index",
  "farmland_wader_index",
  "all_wader_index"
)
missing_wader_layer_ids <- setdiff(
  required_wader_layer_ids,
  wader_comparison_lookup$layer_id
)

if (
  length(missing_wader_layer_ids) > 0 ||
    nrow(wader_comparison_lookup) != length(required_wader_layer_ids) ||
    anyDuplicated(wader_comparison_lookup$layer_id)
) {
  stop(
    "Wader comparison lookup must contain exactly one row for each of: ",
    paste(required_wader_layer_ids, collapse = ", "),
    "."
  )
}

if (length(missing_wader_comparison_rasters) > 0) {
  stop(
    "Wader comparison rasters are missing:\n",
    paste(missing_wader_comparison_rasters, collapse = "\n")
  )
}

wader_comparison_colours <- c(
  "#ffffff", "#fee391", "#fe9929", "#cc4c02", "#662506"
)

wader_class_values <- 1:5
wader_class_labels <- c(
  "Very low", "Low", "Moderate", "High", "Very high"
)
wader_class_label_lookup <- setNames(
  wader_class_labels,
  as.character(wader_class_values)
)

make_wader_comparison_layer <- function(layer_id) {
  layer_row <- wader_comparison_lookup |>
    filter(.data$layer_id == .env$layer_id) |>
    slice(1)

  if (nrow(layer_row) != 1) {
    stop("Unknown wader comparison layer: ", layer_id)
  }

  list(
    raster = terra::rast(layer_row$raster_path[[1]]),
    label = layer_row$layer_label[[1]],
    legend_title = layer_row$legend_title[[1]],
    limits = wader_class_values,
    palette = leaflet::colorFactor(
      palette = wader_comparison_colours,
      domain = wader_class_values,
      ordered = TRUE,
      na.color = "transparent"
    )
  )
}

# ----------------------------
# 1c. Grouped woodland bird indices used throughout the app
# ----------------------------

woodland_index_lookup_path <- file.path(
  lookup_dir,
  "woodland_bird_index_lookup.rds"
)

if (!file.exists(woodland_index_lookup_path)) {
  stop(
    "Cannot find woodland_bird_index_lookup.rds. The deployment package ",
    "is incomplete."
  )
}

woodland_index_required_columns <- c(
  "source_type", "index_id", "species", "index_label", "species_name",
  "climate_id", "climate_label", "scenario_id", "scenario_label",
  "map_kind", "map_label", "legend_title", "minimum", "maximum",
  "constituent_species", "prediction_raster_rel_path",
  "absolute_change_raster_rel_path", "comparison_raster_rel_path",
  "q99_species", "display_absolute_change_limit",
  "maximum_absolute_change", "baseline_q95_reference",
  "q95_abs_scaled_change", "mean_prediction",
  "mean_baseline_prediction", "percent_change_in_total",
  "percentage_change_in_mean", "n_tetrads", "n_tetrads_changed",
  "total_additional_TOW_ha", "selected_model_type"
)

woodland_index_lookup <- readRDS(woodland_index_lookup_path)
missing_woodland_index_columns <- setdiff(
  woodland_index_required_columns,
  names(woodland_index_lookup)
)

if (length(missing_woodland_index_columns) > 0) {
  stop(
    "The woodland bird index lookup has the wrong schema. Missing columns: ",
    paste(missing_woodland_index_columns, collapse = ", ")
  )
}

woodland_index_species_order <- c(
  "COMPOSITE", "SHRUB_INDEX", "MATURE_INDEX"
)
woodland_index_ids <- c(
  "declining_woodland_bird_index",
  "shrub_favouring_bird_index",
  "mature_woodland_bird_index"
)
woodland_index_id_by_species <- c(
  COMPOSITE = "declining_woodland_bird_index",
  SHRUB_INDEX = "shrub_favouring_bird_index",
  MATURE_INDEX = "mature_woodland_bird_index"
)

woodland_index_lookup <- woodland_index_lookup |>
  filter(source_type == "management") |>
  mutate(
    minimum = as.numeric(minimum),
    maximum = as.numeric(maximum),
    prediction_raster_path = normalizePath(
      file.path(project_dir, prediction_raster_rel_path),
      winslash = "/",
      mustWork = FALSE
    ),
    absolute_change_raster_path = if_else(
      is.na(absolute_change_raster_rel_path) |
        absolute_change_raster_rel_path == "",
      NA_character_,
      normalizePath(
        file.path(project_dir, absolute_change_raster_rel_path),
        winslash = "/",
        mustWork = FALSE
      )
    ),
    comparison_raster_path = normalizePath(
      file.path(project_dir, comparison_raster_rel_path),
      winslash = "/",
      mustWork = FALSE
    )
  )

if (!"management" %in% woodland_index_lookup$source_type) {
  stop(
    "The woodland bird index lookup does not include Woodland Expansion ",
    "layers."
  )
}

index_coverage <- woodland_index_lookup |>
  count(source_type, index_id, species, climate_id, name = "n_scenarios") |>
  mutate(
    expected_scenarios = if_else(source_type == "management", 5L, 3L)
  )

if (
  nrow(index_coverage) != 6L ||
    any(!index_coverage$index_id %in% woodland_index_ids) ||
    any(!index_coverage$species %in% woodland_index_species_order) ||
    any(
      index_coverage$index_id !=
        unname(woodland_index_id_by_species[index_coverage$species])
    ) ||
    any(index_coverage$n_scenarios != index_coverage$expected_scenarios)
) {
  stop(
    "The woodland bird index lookup does not contain all three indices for ",
    "both climate periods and all Woodland Expansion scenarios."
  )
}

missing_woodland_index_rasters <- unique(c(
  woodland_index_lookup$prediction_raster_path[
    !file.exists(woodland_index_lookup$prediction_raster_path)
  ],
  woodland_index_lookup$absolute_change_raster_path[
    !is.na(woodland_index_lookup$absolute_change_raster_path) &
      !file.exists(woodland_index_lookup$absolute_change_raster_path)
  ],
  woodland_index_lookup$comparison_raster_path[
    !file.exists(woodland_index_lookup$comparison_raster_path)
  ]
))

if (length(missing_woodland_index_rasters) > 0) {
  stop(
    "Woodland bird index rasters are missing:\n",
    paste(missing_woodland_index_rasters, collapse = "\n")
  )
}

# ----------------------------
# 1d. Case-study summaries (Willow Warbler and Scotland walk-throughs)
# ----------------------------

case_study_path <- file.path(
  project_dir, "data", "case_studies", "case_studies.rds"
)

if (!file.exists(case_study_path)) {
  stop(
    "Cannot find data/case_studies/case_studies.rds. The deployment ",
    "package is incomplete."
  )
}

case_study_data <- readRDS(case_study_path)
case_study_missing_parts <- setdiff(
  c("ww_table", "scot_side", "scot_la", "side_counts", "la_wader", "settings"),
  names(case_study_data)
)

if (length(case_study_missing_parts) > 0) {
  stop(
    "The case-study summaries have the wrong structure. Missing: ",
    paste(case_study_missing_parts, collapse = ", ")
  )
}

# Percentage with a sign, e.g. "+27%" or "-46%".
cs_pct <- function(x, digits = 0) {
  paste0(
    ifelse(x > 0, "+", ifelse(x < 0, "−", "")),
    formatC(abs(x), format = "f", digits = digits),
    "%"
  )
}

# Percentage as a shaded HTML cell: blue for a decrease, red for an increase,
# darker for larger changes (under 25%, 25-49%, 50% or more).
cs_shaded_pct <- function(x, digits = 0) {
  shade <- function(v) {
    level <- findInterval(abs(v), c(25, 50)) + 1
    fills <- if (v < 0) c("#c6dbef", "#6baed6", "#2171b5") else c("#fcbba1", "#fb6a4a", "#cb181d")
    list(fill = fills[[level]], text = if (level == 3) "#ffffff" else "#1d1d1b")
  }
  vapply(seq_along(x), function(i) {
    s <- shade(x[[i]])
    paste0(
      "<div style='background:", s$fill, ";color:", s$text,
      ";padding:2px 8px;text-align:center;border-radius:3px;'>",
      cs_pct(x[[i]], digits), "</div>"
    )
  }, character(1))
}

# One value from the Scotland side or local-authority summaries.
cs_scot_value <- function(table, unit, group, scenario, column,
                          climate = "current") {
  row <- table[
    table$unit_label == unit & table$grp == group &
      table$scenario_id == scenario & table$climate_id == climate,
  ]
  stopifnot(nrow(row) == 1)
  row[[column]]
}

cs_ww_band <- function(band_index, column) {
  case_study_data$ww_table[[column]][[band_index]]
}

cs_side_share <- function(side, column) {
  case_study_data$side_counts[[column]][
    case_study_data$side_counts$Side == side
  ]
}

# ----------------------------
# 2. Preprocessed England Trees Outside Woodland rasters
# ----------------------------

tow_raster_lookup_path <- file.path(
  lookup_dir,
  "tow_raster_lookup.rds"
)

if (!file.exists(tow_raster_lookup_path)) {
  stop(
    "Cannot find TOW raster lookup file: ",
    tow_raster_lookup_path,
    "\nThe deployment package is incomplete."
  )
}

tow_raster_lookup <- readRDS(tow_raster_lookup_path)

tow_lookup_required_cols <- c(
  "species",
  "species_name",
  "scenario_id",
  "scenario_label",
  "q99_species",
  "raster_rel_path",
  "display_absolute_change_limit",
  "maximum_absolute_change",
  "baseline_q95_reference",
  "q95_abs_scaled_change",
  "absolute_change_raster_rel_path",
  "mean_prediction",
  "selected_model_type",
  "percentage_change_in_mean",
  "n_tetrads_changed",
  "total_additional_TOW_ha"
)

tow_lookup_missing_cols <- setdiff(
  tow_lookup_required_cols,
  names(tow_raster_lookup)
)

if (length(tow_lookup_missing_cols) > 0) {
  stop(
    "TOW raster lookup is missing required columns: ",
    paste(tow_lookup_missing_cols, collapse = ", "),
    "\nLookup opened: ", tow_raster_lookup_path
  )
}

# Every Trees Outside Woodland scenario identifier used by the app, with its
# climate period, intervention and matching-climate baseline. All scenario
# lookups go through this table rather than parsing the identifier text.
tow_scenario_register <- tibble::tribble(
  ~scenario_id, ~climate_id, ~intervention_id, ~baseline_scenario_id,
  "current__no_TOW_change", "current", "no_TOW_change",
  "current__no_TOW_change",
  "current__uniform_plus_5pct", "current", "uniform_plus_5pct",
  "current__no_TOW_change",
  "current__targeted_minimum_5pct", "current", "targeted_minimum_5pct",
  "current__no_TOW_change",
  "future_2061_2080__no_TOW_change", "future_2061_2080", "no_TOW_change",
  "future_2061_2080__no_TOW_change",
  "future_2061_2080__uniform_plus_5pct", "future_2061_2080",
  "uniform_plus_5pct", "future_2061_2080__no_TOW_change",
  "future_2061_2080__targeted_minimum_5pct", "future_2061_2080",
  "targeted_minimum_5pct", "future_2061_2080__no_TOW_change"
)

tow_climate_labels <- c(
  current = "Current climate",
  future_2061_2080 = "Climate 2061–2080"
)

tow_intervention_labels <- c(
  no_TOW_change = "Baseline",
  uniform_plus_5pct = "Widespread expansion",
  targeted_minimum_5pct = "Expansion in least-wooded tetrads"
)

tow_scenario_order <- tow_scenario_register$scenario_id

tow_baseline_scenario_ids <- tow_scenario_register$scenario_id[
  tow_scenario_register$intervention_id == "no_TOW_change"
]

# Only these four focal species are shown for Trees Outside Woodland. They
# were selected using random five-fold cross-validation (manuscript 2.4).
tow_supported_species <- c("BF", "RT", "ST", "TP")

tow_register_rows <- function(scenario_id) {
  rows <- match(scenario_id, tow_scenario_register$scenario_id)

  if (anyNA(rows)) {
    stop(
      "Unknown Trees Outside Woodland scenario: ",
      paste(unique(scenario_id[is.na(rows)]), collapse = ", ")
    )
  }

  rows
}

tow_raster_lookup <- tow_raster_lookup |>
  filter(
    species %in% tow_supported_species,
    scenario_id %in% tow_scenario_order
  ) |>
  mutate(
    q99_species = as.numeric(q99_species),
    display_absolute_change_limit =
      as.numeric(display_absolute_change_limit),
    maximum_absolute_change = as.numeric(maximum_absolute_change),
    baseline_q95_reference = as.numeric(baseline_q95_reference),
    q95_abs_scaled_change = as.numeric(q95_abs_scaled_change),
    mean_prediction = as.numeric(mean_prediction),
    percentage_change_in_mean = as.numeric(percentage_change_in_mean),
    n_tetrads_changed = as.numeric(n_tetrads_changed),
    total_additional_TOW_ha = as.numeric(total_additional_TOW_ha),
    raster_path = file.path(project_dir, raster_rel_path),
    raster_path = normalizePath(raster_path, winslash = "/", mustWork = FALSE),
    absolute_change_raster_path = if_else(
      is.na(absolute_change_raster_rel_path) |
        absolute_change_raster_rel_path == "",
      NA_character_,
      normalizePath(
        file.path(project_dir, absolute_change_raster_rel_path),
        winslash = "/",
        mustWork = FALSE
      )
    )
  )

tow_lookup_coverage <- tow_raster_lookup |>
  count(species, scenario_id, name = "n_rows")

if (
  nrow(tow_lookup_coverage) !=
    length(tow_supported_species) * length(tow_scenario_order) ||
    any(tow_lookup_coverage$n_rows != 1L) ||
    !setequal(tow_lookup_coverage$species, tow_supported_species) ||
    !setequal(tow_lookup_coverage$scenario_id, tow_scenario_order)
) {
  stop(
    "The TOW lookup must contain exactly one row for each supported species ",
    "and scenario. Expected species: ",
    paste(tow_supported_species, collapse = ", "),
    ". Expected scenarios: ",
    paste(tow_scenario_order, collapse = ", "),
    "."
  )
}

baseline_tow_raster_paths <- tow_raster_lookup |>
  filter(scenario_id %in% tow_baseline_scenario_ids) |>
  pull(raster_path)

missing_tow_rasters <- baseline_tow_raster_paths[
  is.na(baseline_tow_raster_paths) |
    !file.exists(baseline_tow_raster_paths)
]

if (length(missing_tow_rasters) > 0) {
  stop(
    "Some TOW raster files listed in tow_raster_lookup.rds are missing:\n",
    paste(unique(missing_tow_rasters), collapse = "\n")
  )
}

all_tow_absolute_change_rasters <- tow_raster_lookup |>
  filter(!scenario_id %in% tow_baseline_scenario_ids) |>
  pull(absolute_change_raster_path) |>
  unique()

missing_tow_absolute_change_rasters <-
  all_tow_absolute_change_rasters[
    is.na(all_tow_absolute_change_rasters) |
      !file.exists(all_tow_absolute_change_rasters)
  ]

if (length(missing_tow_absolute_change_rasters) > 0) {
  stop(
    "Some TOW absolute-change rasters are missing from the deployment package."
  )
}

tow_species_choices_tbl <- tow_raster_lookup |>
  distinct(species, species_name) |>
  arrange(species_name)

tow_species_choices_named <- setNames(
  tow_species_choices_tbl$species,
  tow_species_choices_tbl$species_name
)

tow_map_climate_choices_named <- setNames(
  names(tow_climate_labels),
  unname(tow_climate_labels)
)

tow_map_intervention_choices_named <- setNames(
  c("uniform_plus_5pct", "targeted_minimum_5pct"),
  unname(tow_intervention_labels[c("uniform_plus_5pct", "targeted_minimum_5pct")])
)

tow_area_intervention_choices_named <- setNames(
  names(tow_intervention_labels),
  unname(tow_intervention_labels)
)

tow_area_intervention_order <- names(tow_intervention_labels)

tow_map_scenario_id <- function(climate_id, intervention_id) {
  rows <- match(
    paste(climate_id, intervention_id),
    paste(
      tow_scenario_register$climate_id,
      tow_scenario_register$intervention_id
    )
  )

  if (anyNA(rows)) {
    stop(
      "No Trees Outside Woodland scenario for climate/intervention: ",
      paste(
        unique(paste(climate_id, intervention_id, sep = " / ")[is.na(rows)]),
        collapse = ", "
      )
    )
  }

  tow_scenario_register$scenario_id[rows]
}

tow_baseline_scenario_id <- function(scenario_id) {
  tow_scenario_register$baseline_scenario_id[tow_register_rows(scenario_id)]
}

tow_map_climate_label <- function(scenario_id) {
  unname(tow_climate_labels[
    tow_scenario_register$climate_id[tow_register_rows(scenario_id)]
  ])
}

tow_map_intervention_label <- function(scenario_id) {
  unname(tow_intervention_labels[
    tow_scenario_register$intervention_id[tow_register_rows(scenario_id)]
  ])
}

tow_palette <- c(
  "#2166ac",
  "#67a9cf",
  "#d1e5f0",
  "#f7f7f7",
  "#fddbc7",
  "#ef8a62",
  "#b2182b"
)

make_tow_prediction_layer <- function(sp, scen) {
  lyr_row <- tow_raster_lookup |>
    filter(
      species == sp,
      scenario_id == scen
    ) |>
    slice(1)

  if (nrow(lyr_row) == 0) {
    stop("No preprocessed TOW raster for species/scenario: ", sp, " / ", scen)
  }

  raster_path <- lyr_row$absolute_change_raster_path[[1]]

  if (!file.exists(raster_path)) {
    stop("TOW absolute-change raster file does not exist: ", raster_path)
  }

  display_limit <- universal_scaled_change_limit
  baseline_reference <- lyr_row$baseline_q95_reference[[1]]

  list(
    raster = 100 * terra::rast(raster_path) / baseline_reference,
    palette = local({
      display_limit_value <- display_limit
      base_palette <- leaflet::colorNumeric(
        palette = tow_palette,
        domain = c(-display_limit, display_limit),
        na.color = "transparent"
      )

      clamped_palette <- function(values) {
        base_palette(
          emphasise_scaled_change(
            values,
            display_limit_value
          )
        )
      }

      attributes(clamped_palette) <- attributes(base_palette)
      clamped_palette
    }),
    display_limit = display_limit,
    summary = lyr_row
  )
}

england_bounds <- list(
  xmin = -6.6,
  xmax = 2.0,
  ymin = 49.8,
  ymax = 55.9
)

# ----------------------------
# 4. Canopy Roughness Index raster and tab - currently disabled
# ----------------------------

# The Canopy Roughness Index tab is disabled.

# ----------------------------
# 5. Preprocessed strategic nature-recovery areas + summaries
# ----------------------------

strategic_areas_display_path <- file.path(
  strategic_dir,
  "strategic_areas_display_4326.rds"
)

strategic_areas_extraction_path <- file.path(
  strategic_dir,
  "strategic_areas_extraction_3857.rds"
)

preprocessed_paths <- c(
  strategic_areas_display_path,
  strategic_areas_extraction_path
)

missing_preprocessed <- preprocessed_paths[!file.exists(preprocessed_paths)]

if (length(missing_preprocessed) > 0) {
  stop(
    "Missing preprocessed strategic-area files:\n",
    paste(missing_preprocessed, collapse = "\n")
  )
}

lnrs_sf <- readRDS(strategic_areas_display_path)
lnrs_sf_3857 <- readRDS(strategic_areas_extraction_path)

if (
  !inherits(lnrs_sf, "sf") || nrow(lnrs_sf) == 0 ||
    !inherits(lnrs_sf_3857, "sf") || nrow(lnrs_sf_3857) == 0
) {
  stop("Preprocessed strategic area display layer is not a non-empty sf object.")
}

required_area_cols <- c(
  ".lnrs_id",
  ".lnrs_name",
  ".area_framework",
  ".lnrs_area_km2"
)

missing_area_cols <- setdiff(required_area_cols, names(lnrs_sf))

missing_extraction_area_cols <- setdiff(
  required_area_cols,
  names(lnrs_sf_3857)
)

if (
  length(missing_area_cols) > 0 ||
    length(missing_extraction_area_cols) > 0
) {
  stop(
    "Preprocessed strategic-area layers are missing required columns. ",
    "Display layer: ", paste(missing_area_cols, collapse = ", "),
    "; extraction layer: ",
    paste(missing_extraction_area_cols, collapse = ", ")
  )
}

# The strategic-area preprocessing script writes exactly these three framework
# labels. Each has a fixed map colour.
area_framework_colour_lookup <- c(
  "England LNRS" = "#5e9732",
  "Scotland Local Authority" = "#9b5ba4",
  "Wales Area Statement" = "#568ebd",
  "Country" = "#3d3d3d"
)

unexpected_area_frameworks <- setdiff(
  unique(lnrs_sf$.area_framework),
  names(area_framework_colour_lookup)
)

if (length(unexpected_area_frameworks) > 0) {
  stop(
    "The strategic-area display layer contains unexpected .area_framework ",
    "values: ", paste(unexpected_area_frameworks, collapse = ", ")
  )
}

extraction_order <- match(lnrs_sf$.lnrs_id, lnrs_sf_3857$.lnrs_id)

if (anyNA(extraction_order)) {
  stop(
    "The strategic-area display and extraction layers contain different ",
    "area identifiers."
  )
}

lnrs_sf_3857 <- lnrs_sf_3857[extraction_order, ]

area_choices_tbl <- lnrs_sf |>
  sf::st_drop_geometry() |>
  distinct(.lnrs_id, .lnrs_name, .area_framework) |>
  arrange(.area_framework, .lnrs_name) |>
  mutate(
    area_choice_label = if_else(
      .area_framework == "Country",
      paste0(.lnrs_name, " — whole country"),
      paste0(.lnrs_name, " — ", .area_framework)
    )
  )

# Start on the first named area (not the whole-country entries, which are listed first).
default_area_id <- area_choices_tbl$.lnrs_id[
  area_choices_tbl$.area_framework != "Country"
][[1]]

area_choices_named <- setNames(
  as.character(area_choices_tbl$.lnrs_id),
  area_choices_tbl$area_choice_label
)

area_framework_palette <- leaflet::colorFactor(
  palette = unname(area_framework_colour_lookup),
  levels = names(area_framework_colour_lookup)
)

fmt_popup_num <- function(x, digits = 3) {
  ok <- !is.na(x) & is.finite(x)
  ifelse(
    ok,
    formatC(x, format = "f", digits = digits, big.mark = ","),
    "No data"
  )
}
