library(sf)
library(dplyr)
library(readr)
library(htmltools)

# ============================================================
# Preprocess strategic-area boundaries and LNRS summary tables
# for the Woodland Opportunities Shiny app.
#
# This version writes deploy-ready files DIRECTLY into the Shiny app folder,
# so you do not have to manually copy outputs after preprocessing.
#
# Main project inputs are read from:
#   <WO_DATA_DIR>
#
# Deploy-ready Shiny outputs are saved to:
#   <WO_DATA_DIR>/shiny app
# ============================================================

# Edit this if needed. If the path does not exist, the script uses getwd().
project_dir <- Sys.getenv("WO_DATA_DIR", "model_data")

if (!dir.exists(project_dir)) {
  project_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
}

shiny_app_dir <- file.path(project_dir, "shiny app")

if (!dir.exists(shiny_app_dir)) {
  stop(
    "Cannot find the Shiny app folder: ", shiny_app_dir,
    "\nCreate this folder or edit shiny_app_dir near the top of the script."
  )
}

message("Using project_dir: ", project_dir)
message("Using shiny_app_dir: ", shiny_app_dir)

# Strategic-area outputs used by the LNRS / Strategic Areas and Area summary tabs.
out_dir <- file.path(
  shiny_app_dir,
  "dj_data",
  "checked_inputs",
  "shiny_preprocessed"
)

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# Display simplification tolerance for web map polygons, in metres.
# 250 = light; 500 = sensible first choice; 1000 = more aggressive.
display_simplify_tolerance_m <- 500

# ----------------------------
# Species-name lookup
# ----------------------------

lookup_candidates <- c(
  file.path(project_dir, "example_tetrad_app_data", "uk_prediction_lookup.csv"),
  file.path("example_tetrad_app_data", "uk_prediction_lookup.csv")
)

lookup_path <- lookup_candidates[file.exists(lookup_candidates)][1]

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
  COMPOSITE = "Composite bird index"
)

if (!is.na(lookup_path) && file.exists(lookup_path)) {
  lookup_species_names <- readr::read_csv(
    lookup_path,
    show_col_types = FALSE
  ) |>
    distinct(species_code, species_name) |>
    filter(
      !is.na(species_code),
      !is.na(species_name)
    )

  file_species_lookup <- setNames(
    lookup_species_names$species_name,
    lookup_species_names$species_code
  )

  species_name_lookup <- c(
    file_species_lookup,
    species_name_lookup[!names(species_name_lookup) %in% names(file_species_lookup)]
  )
}

species_display_name <- function(x) {
  out <- unname(species_name_lookup[x])

  ifelse(
    is.na(out) | out == "",
    x,
    out
  )
}

scenario_label_clean <- function(scenario_id, scenario_label = scenario_id) {
  dplyr::case_when(
    scenario_id == "baseline" ~ "Baseline climate",
    scenario_id == "climate_2061_2080" ~ "Scenario 1: future climate, no change to woodland",
    scenario_id == "current_broadleaved_plus_10pct" ~ "Scenario 2: current climate + 10% broadleaved woodland",
    scenario_id == "current_conifer_plus_10pct" ~ "Scenario 3: current climate + 10% conifer woodland",
    scenario_id == "climate_2061_2080_broadleaved_plus_10pct" ~ "Scenario 4: future climate + 10% broadleaved woodland",
    scenario_id == "climate_2061_2080_conifer_plus_10pct" ~ "Scenario 5: future climate + 10% conifer woodland",
    TRUE ~ as.character(scenario_label)
  )
}

# ----------------------------
# Load GAM prediction tables and add composite index
# ----------------------------

gam_baseline_pred_path <- file.path(
  project_dir,
  "dj_outputs/predictions/gam_no_coords/gam_baseline_predictions_no_coords_long.rds"
)

gam_future_pred_path <- file.path(
  project_dir,
  "dj_outputs/predictions/gam_no_coords/gam_2061_2080_predictions_no_coords_long.rds"
)

gam_woodland_10pct_pred_path <- file.path(
  project_dir,
  "dj_outputs/predictions/gam_no_coords/gam_predictions_no_coords_woodland_10pct_scenarios_long.rds"
)

if (!file.exists(gam_baseline_pred_path)) {
  stop("Cannot find baseline GAM predictions file: ", gam_baseline_pred_path)
}

if (!file.exists(gam_future_pred_path)) {
  stop("Cannot find future-climate GAM predictions file: ", gam_future_pred_path)
}

if (!file.exists(gam_woodland_10pct_pred_path)) {
  stop(
    "Cannot find 10% woodland GAM scenario predictions file: ",
    gam_woodland_10pct_pred_path,
    "
Run 09_predict_gam_woodland_10pct_scenarios_no_coords.R first."
  )
}

# The lightweight app uses pre-generated GeoTIFFs. These large prediction RDS
# files are read here as preprocessing sources but are deliberately not copied
# into the Shiny deployment folder.

gam_baseline_pred_tbl <- readRDS(gam_baseline_pred_path)
gam_future_pred_tbl <- readRDS(gam_future_pred_path)
gam_woodland_10pct_pred_tbl <- readRDS(gam_woodland_10pct_pred_path)

if (inherits(gam_baseline_pred_tbl, "sf")) {
  gam_baseline_pred_tbl <- sf::st_drop_geometry(gam_baseline_pred_tbl)
}

if (inherits(gam_future_pred_tbl, "sf")) {
  gam_future_pred_tbl <- sf::st_drop_geometry(gam_future_pred_tbl)
}

if (inherits(gam_woodland_10pct_pred_tbl, "sf")) {
  gam_woodland_10pct_pred_tbl <- sf::st_drop_geometry(gam_woodland_10pct_pred_tbl)
}

gam_pred_tbl <- bind_rows(
  gam_baseline_pred_tbl,
  gam_future_pred_tbl,
  gam_woodland_10pct_pred_tbl
)

gam_required_cols <- c(
  "tetrad_id",
  "easting",
  "northing",
  "species",
  "scenario_id",
  "scenario_label",
  "prediction"
)

gam_missing_cols <- setdiff(
  gam_required_cols,
  names(gam_pred_tbl)
)

if (length(gam_missing_cols) > 0) {
  stop(
    "GAM prediction files are missing required columns: ",
    paste(gam_missing_cols, collapse = ", ")
  )
}

gam_pred_tbl <- gam_pred_tbl |>
  mutate(
    easting = as.numeric(easting),
    northing = as.numeric(northing),
    prediction = pmax(as.numeric(prediction), 0),
    scenario_label_clean = scenario_label_clean(scenario_id, scenario_label)
  ) |>
  filter(
    !is.na(tetrad_id),
    !is.na(easting),
    !is.na(northing),
    !is.na(prediction)
  )

# Composite bird index: each species scaled by its own 99th percentile, capped at 1,
# then averaged across species for each 2 km cell and scenario.
gam_species_scale_for_composite <- gam_pred_tbl |>
  group_by(species) |>
  summarise(
    q99_species = quantile(prediction, 0.99, na.rm = TRUE),
    max_species = max(prediction, na.rm = TRUE),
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

gam_composite_tbl <- gam_pred_tbl |>
  left_join(
    gam_species_scale_for_composite |>
      select(species, q99_species),
    by = "species"
  ) |>
  mutate(
    prediction_scaled = pmin(prediction / q99_species, 1)
  ) |>
  group_by(
    tetrad_id,
    easting,
    northing,
    scenario_id,
    scenario_label,
    scenario_label_clean
  ) |>
  summarise(
    prediction = mean(prediction_scaled, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    species = "COMPOSITE"
  )

gam_pred_tbl <- bind_rows(
  gam_pred_tbl,
  gam_composite_tbl |>
    select(
      tetrad_id,
      easting,
      northing,
      species,
      scenario_id,
      scenario_label,
      scenario_label_clean,
      prediction
    )
)

# ----------------------------
# Boundary helper functions
# ----------------------------

empty_area_sf <- function(crs = 27700) {
  sf::st_sf(
    .lnrs_name = character(),
    .area_framework = character(),
    geometry = sf::st_sfc(crs = crs)
  )
}

first_existing_path <- function(paths, label) {
  out <- paths[file.exists(paths)][1]

  if (is.na(out) || !file.exists(out)) {
    stop(
      "Cannot find ", label, ". Expected one of:\n",
      paste(paths, collapse = "\n")
    )
  }

  out
}

read_zipped_vector <- function(zip_path, layer_label, file_pattern = NULL) {

  if (!file.exists(zip_path)) {
    stop("Cannot find ", layer_label, " zip file: ", zip_path)
  }

  unzip_dir <- tempfile(
    pattern = paste0(
      "woodland_opportunities_",
      gsub("[^A-Za-z0-9]+", "_", tolower(layer_label)),
      "_"
    )
  )

  dir.create(unzip_dir, recursive = TRUE, showWarnings = FALSE)
  unzip(zip_path, exdir = unzip_dir)

  vector_files <- list.files(
    unzip_dir,
    pattern = "\\.(gpkg|shp|geojson|json)$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )

  if (length(vector_files) == 0) {
    stop("No vector file found after unzipping: ", zip_path)
  }

  if (!is.null(file_pattern)) {
    matching_files <- vector_files[
      grepl(file_pattern, basename(vector_files), ignore.case = TRUE)
    ]

    if (length(matching_files) > 0) {
      vector_files <- matching_files
    }
  }

  file_priority <- case_when(
    grepl("\\.gpkg$", vector_files, ignore.case = TRUE) ~ 1L,
    grepl("\\.shp$", vector_files, ignore.case = TRUE) ~ 2L,
    grepl("\\.geojson$", vector_files, ignore.case = TRUE) ~ 3L,
    grepl("\\.json$", vector_files, ignore.case = TRUE) ~ 4L,
    TRUE ~ 99L
  )

  vector_path <- vector_files[order(file_priority, vector_files)][1]

  message("Reading ", layer_label, " from: ", vector_path)

  out <- tryCatch(
    sf::st_read(
      vector_path,
      quiet = TRUE,
      options = "ENCODING=LATIN1"
    ),
    error = function(e) {
      sf::st_read(
        vector_path,
        quiet = TRUE
      )
    }
  )

  if (!inherits(out, "sf") || nrow(out) == 0) {
    stop("Could not read a non-empty sf layer for ", layer_label, ".")
  }

  out
}

standardise_area_layer <- function(x, framework, name_candidates, default_prefix) {

  if (is.null(x) || !inherits(x, "sf") || nrow(x) == 0) {
    return(empty_area_sf(27700))
  }

  if (is.na(sf::st_crs(x))) {
    stop(framework, " boundary layer has no CRS.")
  }

  x <- x |>
    sf::st_zm(drop = TRUE, what = "ZM") |>
    sf::st_make_valid() |>
    sf::st_transform(27700)

  # Keep polygonal geometry only if a layer arrives as a geometry collection.
  x <- suppressWarnings(
    sf::st_collection_extract(x, "POLYGON")
  )

  name_col <- name_candidates[
    name_candidates %in% names(x)
  ][1]

  if (!is.na(name_col)) {
    x$.lnrs_name <- as.character(x[[name_col]])
  } else {
    x$.lnrs_name <- paste0(default_prefix, " ", seq_len(nrow(x)))
  }

  x |>
    mutate(
      .lnrs_name = if_else(
        is.na(.lnrs_name) | .lnrs_name == "",
        paste0(default_prefix, " ", row_number()),
        .lnrs_name
      ),
      .area_framework = framework
    ) |>
    select(
      .lnrs_name,
      .area_framework,
      geometry
    )
}

# ----------------------------
# Read and standardise boundaries
# ----------------------------

# England: LNRS areas
lnrs_unzipped_dir <- file.path(project_dir, "data", "LNRS")

lnrs_unzipped_files <- if (dir.exists(lnrs_unzipped_dir)) {
  list.files(
    lnrs_unzipped_dir,
    pattern = "\\.(gpkg|shp|geojson|json)$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )
} else {
  character()
}

lnrs_matching_files <- lnrs_unzipped_files[
  grepl(
    "Local_Nature_Recovery|LNRS|LRNS|Nature_Recovery",
    basename(lnrs_unzipped_files),
    ignore.case = TRUE
  )
]

if (length(lnrs_matching_files) > 0) {
  lnrs_file_priority <- case_when(
    grepl("\\.gpkg$", lnrs_matching_files, ignore.case = TRUE) ~ 1L,
    grepl("\\.shp$", lnrs_matching_files, ignore.case = TRUE) ~ 2L,
    grepl("\\.geojson$", lnrs_matching_files, ignore.case = TRUE) ~ 3L,
    grepl("\\.json$", lnrs_matching_files, ignore.case = TRUE) ~ 4L,
    TRUE ~ 99L
  )

  lnrs_vector_path <- lnrs_matching_files[
    order(lnrs_file_priority, lnrs_matching_files)
  ][1]

  message("Reading England LNRS areas directly from: ", lnrs_vector_path)

  lnrs_raw_sf <- tryCatch(
    sf::st_read(
      lnrs_vector_path,
      quiet = TRUE,
      options = "ENCODING=LATIN1"
    ),
    error = function(e) {
      sf::st_read(lnrs_vector_path, quiet = TRUE)
    }
  )
} else {
  warning(
    "No unzipped England LNRS vector was found in ",
    lnrs_unzipped_dir,
    "; falling back to the ZIP file."
  )

  lnrs_zip_path <- first_existing_path(
    c(
      file.path(project_dir, "data", "LRNS.zip"),
      file.path(project_dir, "data", "LNRS.zip")
    ),
    label = "England LNRS/LRNS zip file"
  )

  lnrs_raw_sf <- read_zipped_vector(
    lnrs_zip_path,
    layer_label = "England LNRS areas",
    file_pattern = "Local_Nature_Recovery|LNRS|LRNS|Nature_Recovery"
  )
}

if (!inherits(lnrs_raw_sf, "sf") || nrow(lnrs_raw_sf) == 0) {
  stop("Could not read a non-empty England LNRS layer.")
}

lnrs_name_candidates <- c(
  "name", "NAME", "Name",
  "lnrs_name", "LNRS_NAME", "LNRS_Name",
  "resp_auth", "RESP_AUTH", "RESPAUTH",
  "responsible_authority", "Responsible_Authority",
  "Area_Name", "AREA_NAME", "AREANAME",
  "Local_Authority", "LOCAL_AUTH",
  "LAD23NM", "LAD22NM", "LPA23NM"
)

england_lnrs_sf <- standardise_area_layer(
  lnrs_raw_sf,
  framework = "England LNRS",
  name_candidates = lnrs_name_candidates,
  default_prefix = "LNRS area"
)

# Wales: NRW Operational Areas / Area Statement geography
wales_zip_path <- first_existing_path(
  c(
    file.path(project_dir, "data", "NRW_AREAS.zip"),
    file.path(project_dir, "data", "Wales_Area_Statements.zip"),
    file.path(project_dir, "data", "NRW_Operational_Areas.zip")
  ),
  label = "Wales NRW_AREAS zip file"
)

wales_raw_sf <- read_zipped_vector(
  wales_zip_path,
  layer_label = "Wales NRW Areas",
  file_pattern = "NRW_AREAS|NRW|AREAS|Area"
)

wales_name_candidates <- c(
  "name", "NAME", "Name",
  "area", "AREA", "Area",
  "area_name", "AREA_NAME", "Area_Name", "AREANAME",
  "operational_area", "OPERATIONAL_AREA",
  "op_area", "OP_AREA",
  "NRW_AREA", "NRW_AREAS",
  "description", "Description", "DESCRIPTIO",
  "label", "LABEL"
)

wales_area_statements_sf <- standardise_area_layer(
  wales_raw_sf,
  framework = "Wales Area Statement",
  name_candidates = wales_name_candidates,
  default_prefix = "Wales Area Statement"
) |>
  filter(
    !grepl("marine|morol", .lnrs_name, ignore.case = TRUE)
  )

# Scotland: Local Authority Areas
scotland_zip_path <- first_existing_path(
  c(
    file.path(project_dir, "data", "LAD.zip"),
    file.path(project_dir, "data", "Scotland_Local_Authorities.zip"),
    file.path(project_dir, "data", "Local_Authority_Districts.zip")
  ),
  label = "Scotland/UK Local Authority District zip file"
)

scotland_raw_sf <- read_zipped_vector(
  scotland_zip_path,
  layer_label = "Local Authority Districts",
  file_pattern = "LAD|Local_Authority|LocalAuthority|District"
)

scotland_code_candidates <- c(
  "LAD24CD", "LAD23CD", "LAD22CD", "LAD21CD",
  "lad24cd", "lad23cd", "lad22cd", "lad21cd",
  "LADCD", "ladcd", "CODE", "Code", "code"
)

scotland_code_col <- scotland_code_candidates[
  scotland_code_candidates %in% names(scotland_raw_sf)
][1]

if (!is.na(scotland_code_col)) {
  scotland_raw_sf <- scotland_raw_sf |>
    filter(grepl("^S", as.character(.data[[scotland_code_col]])))
} else {
  warning(
    "Could not find a LAD code column in LAD.zip. ",
    "The script will use all areas in LAD.zip rather than filtering to Scotland."
  )
}

scotland_name_candidates <- c(
  "LAD24NM", "LAD23NM", "LAD22NM", "LAD21NM",
  "lad24nm", "lad23nm", "lad22nm", "lad21nm",
  "LADNM", "ladnm",
  "name", "NAME", "Name"
)

scotland_la_sf <- standardise_area_layer(
  scotland_raw_sf,
  framework = "Scotland Local Authority",
  name_candidates = scotland_name_candidates,
  default_prefix = "Scottish Local Authority"
)

# ----------------------------
# Accurate analysis layer and simplified display layer
# ----------------------------

strategic_areas_analysis_27700 <- bind_rows(
  england_lnrs_sf,
  wales_area_statements_sf,
  scotland_la_sf
) |>
  sf::st_as_sf() |>
  sf::st_make_valid() |>
  mutate(
    .lnrs_id = row_number(),
    .lnrs_area_km2 = as.numeric(sf::st_area(geometry)) / 1e6
  ) |>
  select(
    .lnrs_id,
    .lnrs_name,
    .area_framework,
    .lnrs_area_km2,
    geometry
  )

if (nrow(strategic_areas_analysis_27700) == 0) {
  stop("No strategic area boundaries were loaded.")
}

message("Loaded ", nrow(strategic_areas_analysis_27700), " strategic areas.")
message("Creating simplified display layer with tolerance: ", display_simplify_tolerance_m, " m")

strategic_areas_display_4326 <- strategic_areas_analysis_27700 |>
  sf::st_simplify(
    dTolerance = display_simplify_tolerance_m,
    preserveTopology = TRUE
  ) |>
  sf::st_make_valid() |>
  sf::st_transform(4326)

# ----------------------------
# Bird-index summaries by strategic area
# ----------------------------

# This uses 2 km prediction-cell coordinates as points and assigns each point to
# the strategic-area polygon it intersects. It is quick and robust for an app.
# If needed later, this can be replaced with area-weighted cell intersections.
gam_cell_points_sf <- gam_pred_tbl |>
  select(
    tetrad_id,
    easting,
    northing
  ) |>
  distinct() |>
  filter(
    !is.na(tetrad_id),
    !is.na(easting),
    !is.na(northing)
  ) |>
  sf::st_as_sf(
    coords = c("easting", "northing"),
    crs = 27700,
    remove = FALSE
  )

lnrs_summary_join_sf <- strategic_areas_analysis_27700 |>
  select(
    .lnrs_id,
    .lnrs_name,
    .area_framework,
    .lnrs_area_km2
  )

message("Assigning 2 km prediction cells to strategic areas...")

cell_lnrs_lookup_tbl <- sf::st_join(
  gam_cell_points_sf,
  lnrs_summary_join_sf,
  join = sf::st_intersects,
  left = FALSE
) |>
  sf::st_drop_geometry() |>
  arrange(
    tetrad_id,
    .lnrs_id
  ) |>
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

message("Assigned ", nrow(cell_lnrs_lookup_tbl), " cells to strategic areas.")

# ----------------------------
# Woodland-cover summaries by strategic area
# ----------------------------

# Uses the checked 2 km modelling data. The script looks for likely columns for
# broadleaved, conifer and ancient woodland cover. Values are converted to
# percentages using simple rules:
#   - 0-1 scale is multiplied by 100;
#   - 0-100 scale is left as-is;
#   - 0-400 values are treated as hectares in a 2 km cell and converted to %.

checked_input_path <- file.path(
  project_dir,
  "dj_data",
  "checked_inputs",
  "2km_res_all_data.rds"
)

if (!file.exists(checked_input_path)) {
  stop("Cannot find checked 2 km input data for woodland summaries: ", checked_input_path)
}

checked_data_tbl <- readRDS(checked_input_path)

if (inherits(checked_data_tbl, "sf")) {
  checked_data_tbl <- sf::st_drop_geometry(checked_data_tbl)
}

first_existing_col <- function(x, candidates) {
  out <- candidates[candidates %in% names(x)][1]
  if (length(out) == 0 || is.na(out)) NA_character_ else out
}

mean_or_na <- function(x) {
  if (all(is.na(x))) {
    NA_real_
  } else {
    mean(x, na.rm = TRUE)
  }
}

normalise_cover_pct <- function(x) {
  x <- as.numeric(x)
  mx <- suppressWarnings(max(x, na.rm = TRUE))

  if (!is.finite(mx)) {
    return(x)
  }

  if (mx <= 1.5) {
    return(x * 100)
  }

  if (mx <= 100) {
    return(x)
  }

  # If values look like hectares in a 2 km cell, convert to percentage.
  # A 2 km x 2 km cell is 400 ha.
  if (mx <= 400) {
    return((x / 400) * 100)
  }

  warning(
    "Woodland-cover values are larger than expected for percentage/hectare data. ",
    "Leaving them unscaled. Check units in 2km_res_all_data.rds."
  )
  x
}

broadleaved_col <- first_existing_col(
  checked_data_tbl,
  c(
    "broadleaved", "Broadleaved", "broadleaf", "Broadleaf",
    "broadleaved_woodland", "Broadleaved_woodland", "Broadleaved_Woodland",
    "broadleaved_cover", "Broadleaved_cover", "broadleaved_pct"
  )
)

conifer_col <- first_existing_col(
  checked_data_tbl,
  c(
    "conifer", "Conifer", "coniferous", "Coniferous",
    "conifer_woodland", "Conifer_woodland", "Conifer_Woodland",
    "conifer_cover", "Conifer_cover", "conifer_pct"
  )
)

ancient_col <- first_existing_col(
  checked_data_tbl,
  c(
    "ancient", "Ancient", "ancient_woodland", "Ancient_woodland",
    "Ancient_Woodland", "ancientwoodland", "AncientWoodland",
    "ancient_cover", "Ancient_cover", "ancient_pct",
    "AWI", "awi"
  )
)

message("Woodland summary columns used:")
message("  broadleaved: ", ifelse(is.na(broadleaved_col), "not found", broadleaved_col))
message("  conifer: ", ifelse(is.na(conifer_col), "not found", conifer_col))
message("  ancient woodland: ", ifelse(is.na(ancient_col), "not found", ancient_col))

if (!"tetrad_id" %in% names(checked_data_tbl)) {
  stop("2km_res_all_data.rds must contain tetrad_id for woodland summaries.")
}

woodland_cell_tbl <- checked_data_tbl |>
  transmute(
    tetrad_id = as.character(tetrad_id),
    broadleaved_cover_pct = if (!is.na(broadleaved_col)) normalise_cover_pct(.data[[broadleaved_col]]) else NA_real_,
    conifer_cover_pct = if (!is.na(conifer_col)) normalise_cover_pct(.data[[conifer_col]]) else NA_real_,
    ancient_woodland_cover_pct = if (!is.na(ancient_col)) normalise_cover_pct(.data[[ancient_col]]) else NA_real_
  ) |>
  distinct()

strategic_area_woodland_summary <- woodland_cell_tbl |>
  inner_join(
    cell_lnrs_lookup_tbl |>
      mutate(tetrad_id = as.character(tetrad_id)),
    by = "tetrad_id"
  ) |>
  group_by(
    .lnrs_id,
    .lnrs_name,
    .area_framework,
    .lnrs_area_km2
  ) |>
  summarise(
    broadleaved_cover_pct = mean_or_na(broadleaved_cover_pct),
    conifer_cover_pct = mean_or_na(conifer_cover_pct),
    ancient_woodland_cover_pct = mean_or_na(ancient_woodland_cover_pct),
    .groups = "drop"
  )

# ----------------------------
# Achieved woodland-scenario cover by strategic area
# ----------------------------

woodland_scenario_required_cols <- c(
  "tetrad_id",
  "scenario_id",
  "scenario_label",
  "woodland_added_km2",
  "woodland_target_met",
  "open_available_km2"
)

woodland_scenario_missing_cols <- setdiff(
  woodland_scenario_required_cols,
  names(gam_woodland_10pct_pred_tbl)
)

if (length(woodland_scenario_missing_cols) > 0) {
  stop(
    "Woodland scenario predictions are missing achieved-change columns: ",
    paste(woodland_scenario_missing_cols, collapse = ", ")
  )
}

# Scenario diagnostics are repeated for every species. Retain one record per
# tetrad and scenario before calculating area summaries.
woodland_scenario_cell_tbl <- gam_woodland_10pct_pred_tbl |>
  transmute(
    tetrad_id = as.character(tetrad_id),
    scenario_id,
    scenario_label = scenario_label_clean(scenario_id, scenario_label),
    woodland_added_km2 = as.numeric(woodland_added_km2),
    woodland_target_met = as.logical(woodland_target_met),
    open_available_km2 = as.numeric(open_available_km2)
  ) |>
  distinct() |>
  left_join(
    woodland_cell_tbl,
    by = "tetrad_id"
  ) |>
  mutate(
    woodland_added_cover_pct = 100 * woodland_added_km2 / 4,
    scenario_broadleaved_cover_pct = case_when(
      grepl("broadleaved", scenario_id, ignore.case = TRUE) ~
        broadleaved_cover_pct + woodland_added_cover_pct,
      TRUE ~ broadleaved_cover_pct
    ),
    scenario_conifer_cover_pct = case_when(
      grepl("conifer", scenario_id, ignore.case = TRUE) ~
        conifer_cover_pct + woodland_added_cover_pct,
      TRUE ~ conifer_cover_pct
    ),
    baseline_total_woodland_cover_pct =
      broadleaved_cover_pct + conifer_cover_pct,
    scenario_total_woodland_cover_pct =
      scenario_broadleaved_cover_pct + scenario_conifer_cover_pct
  )

strategic_area_woodland_scenario_summary <- woodland_scenario_cell_tbl |>
  inner_join(
    cell_lnrs_lookup_tbl |>
      mutate(tetrad_id = as.character(tetrad_id)),
    by = "tetrad_id"
  ) |>
  group_by(
    .lnrs_id,
    .lnrs_name,
    .area_framework,
    .lnrs_area_km2,
    scenario_id,
    scenario_label
  ) |>
  summarise(
    n_tetrads = n(),
    n_tetrads_changed = sum(woodland_added_km2 > 0, na.rm = TRUE),
    n_tetrads_target_met = sum(woodland_target_met, na.rm = TRUE),
    pct_tetrads_target_met = 100 * mean(woodland_target_met, na.rm = TRUE),
    total_woodland_added_km2 = sum(woodland_added_km2, na.rm = TRUE),
    mean_woodland_added_km2 = mean(woodland_added_km2, na.rm = TRUE),
    baseline_broadleaved_cover_pct = mean_or_na(broadleaved_cover_pct),
    scenario_broadleaved_cover_pct = mean_or_na(
      scenario_broadleaved_cover_pct
    ),
    baseline_conifer_cover_pct = mean_or_na(conifer_cover_pct),
    scenario_conifer_cover_pct = mean_or_na(
      scenario_conifer_cover_pct
    ),
    baseline_total_woodland_cover_pct = mean_or_na(
      baseline_total_woodland_cover_pct
    ),
    scenario_total_woodland_cover_pct = mean_or_na(
      scenario_total_woodland_cover_pct
    ),
    .groups = "drop"
  )


gam_lnrs_joined_tbl <- gam_pred_tbl |>
  select(
    tetrad_id,
    species,
    scenario_id,
    scenario_label_clean,
    prediction
  ) |>
  inner_join(
    cell_lnrs_lookup_tbl,
    by = "tetrad_id"
  )

lnrs_gam_summary_long <- gam_lnrs_joined_tbl |>
  group_by(
    .lnrs_id,
    .lnrs_name,
    .area_framework,
    .lnrs_area_km2,
    species,
    scenario_id,
    scenario_label_clean
  ) |>
  summarise(
    mean_prediction = mean(prediction, na.rm = TRUE),
    .groups = "drop"
  )

lnrs_gam_summary_baseline <- lnrs_gam_summary_long |>
  filter(scenario_id == "baseline") |>
  transmute(
    .lnrs_id,
    .lnrs_name,
    .area_framework,
    .lnrs_area_km2,
    species,
    baseline_mean = mean_prediction
  )

lnrs_gam_summary_scenarios <- lnrs_gam_summary_long |>
  filter(scenario_id != "baseline") |>
  transmute(
    .lnrs_id,
    .lnrs_name,
    .area_framework,
    .lnrs_area_km2,
    species,
    scenario_id,
    scenario_label = scenario_label_clean,
    scenario_mean = mean_prediction
  )

lnrs_gam_summary_compare <- lnrs_gam_summary_scenarios |>
  left_join(
    lnrs_gam_summary_baseline,
    by = c(
      ".lnrs_id",
      ".lnrs_name",
      ".area_framework",
      ".lnrs_area_km2",
      "species"
    )
  ) |>
  mutate(
    species_name = species_display_name(species),
    mean_pct_change = if_else(
      is.finite(baseline_mean) & baseline_mean > 0,
      100 * (scenario_mean - baseline_mean) / baseline_mean,
      NA_real_
    )
  ) |>
  arrange(
    species_name,
    scenario_label,
    .area_framework,
    .lnrs_name
  )

lnrs_gam_summary_download <- lnrs_gam_summary_compare |>
  transmute(
    species,
    species_name,
    scenario_id,
    scenario_label,
    area_id = .lnrs_id,
    area_name = .lnrs_name,
    framework = .area_framework,
    area_km2 = .lnrs_area_km2,
    baseline_mean,
    scenario_mean,
    mean_pct_change
  ) |>
  left_join(
    strategic_area_woodland_summary |>
      transmute(
        area_id = .lnrs_id,
        broadleaved_cover_pct,
        conifer_cover_pct,
        ancient_woodland_cover_pct
      ),
    by = "area_id"
  )

# ----------------------------
# Save outputs
# ----------------------------

saveRDS(
  strategic_areas_analysis_27700,
  file.path(out_dir, "strategic_areas_analysis_27700.rds")
)

saveRDS(
  strategic_areas_display_4326,
  file.path(out_dir, "strategic_areas_display_4326.rds")
)

saveRDS(
  strategic_area_woodland_summary,
  file.path(out_dir, "strategic_area_woodland_summary.rds")
)

saveRDS(
  strategic_area_woodland_scenario_summary,
  file.path(out_dir, "strategic_area_woodland_scenario_summary.rds")
)

readr::write_csv(
  strategic_area_woodland_scenario_summary,
  file.path(out_dir, "strategic_area_woodland_scenario_summary.csv")
)

readr::write_csv(
  strategic_area_woodland_summary,
  file.path(out_dir, "strategic_area_woodland_summary.csv")
)

saveRDS(
  lnrs_gam_summary_compare,
  file.path(out_dir, "strategic_area_gam_summary_compare.rds")
)

saveRDS(
  lnrs_gam_summary_download,
  file.path(out_dir, "strategic_area_gam_summary_download.rds")
)

readr::write_csv(
  lnrs_gam_summary_download,
  file.path(out_dir, "strategic_area_gam_summary_download.csv")
)

# A small audit file makes it easier to confirm which inputs were used when the
# app was staged for deployment.
preprocessing_run_info <- tibble::tibble(
  item = c(
    "project_dir",
    "shiny_app_dir",
    "strategic_area_output_dir",
    "baseline_prediction_source",
    "future_prediction_source",
    "woodland_10pct_prediction_source",
    "run_time"
  ),
  value = c(
    project_dir,
    shiny_app_dir,
    out_dir,
    gam_baseline_pred_path,
    gam_future_pred_path,
    gam_woodland_10pct_pred_path,
    as.character(Sys.time())
  )
)

readr::write_csv(
  preprocessing_run_info,
  file.path(out_dir, "preprocessing_run_info.csv")
)

message("Done. Saved deploy-ready strategic-area files to:")
message(out_dir)
message("\nStrategic-area files created:")
print(list.files(out_dir, full.names = FALSE))
message("\nApproximate display-layer size:")
print(utils::object.size(strategic_areas_display_4326), units = "auto")
