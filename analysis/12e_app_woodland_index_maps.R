# ============================================================
# 05b_preprocess_wader_and_woodland_index_maps.R
#
# Creates the deliberately compact set of layers used on the app's
# Map comparison page:
#
# Converts Wader_Zonal_Map.csv from 1 km squares to 2 km tetrad layers:
#   1. Curlew index
#   2. Farmland-wader index
#   3. All-wader index (all ten species in the source dataset)
#
# It also combines the nine non-Willow-Tit woodland-bird rasters into:
#   4. Declining woodland bird index
#   5. Shrub-favouring bird index
#   6. Mature woodland bird index
# for the current-climate baseline and four woodland-expansion scenarios.
#
# Source scores of 1--5 are rescaled to 0--100 before aggregation.
# Outputs are written directly into the deployment folder.
# ============================================================

options(scipen = 999)

required_packages <- c("dplyr", "readr", "terra", "tibble")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0) {
  stop("Install required packages: ", paste(missing_packages, collapse = ", "))
}

library(dplyr)
library(readr)
library(terra)
library(tibble)

project_dir <- Sys.getenv("WO_DATA_DIR", "model_data")
input_path <- file.path(project_dir, "dj_data", "Wader_Zonal_Map.csv")
deployment_dir <- file.path(
  project_dir,
  "shiny app",
  "deployment_folder"
)
preprocessed_dir <- file.path(
  deployment_dir,
  "dj_data",
  "checked_inputs",
  "shiny_preprocessed"
)
output_dir <- file.path(preprocessed_dir, "wader_comparison")

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

if (!file.exists(input_path)) {
  stop("Cannot find input file: ", input_path)
}

species_columns <- c(
  "cu", "l", "rk", "sn", "oc",
  "gp", "dn", "cs", "rp", "gk"
)

species_names <- c(
  cu = "Curlew",
  l = "Lapwing",
  rk = "Redshank",
  sn = "Snipe",
  oc = "Oystercatcher",
  gp = "Golden Plover",
  dn = "Dunlin",
  cs = "Common Sandpiper",
  rp = "Ringed Plover",
  gk = "Greenshank"
)

farmland_wader_columns <- c("cu", "rk", "oc", "sn", "l")
all_wader_columns <- species_columns

wader_1km <- readr::read_csv(
  input_path,
  show_col_types = FALSE,
  col_types = cols(
    onekmref = col_character(),
    .default = col_double()
  )
)

required_columns <- c("onekmref", species_columns)
missing_columns <- setdiff(required_columns, names(wader_1km))

if (length(missing_columns) > 0) {
  stop(
    "Wader_Zonal_Map.csv is missing required columns: ",
    paste(missing_columns, collapse = ", ")
  )
}

if (anyDuplicated(wader_1km$onekmref)) {
  stop("onekmref is not unique in Wader_Zonal_Map.csv.")
}

valid_grid_reference <- grepl(
  "^[A-HJ-Z]{2}[0-9]{4}$",
  toupper(trimws(wader_1km$onekmref))
)

if (any(!valid_grid_reference)) {
  stop(
    "Invalid 1 km grid references found. First examples: ",
    paste(head(wader_1km$onekmref[!valid_grid_reference], 10), collapse = ", ")
  )
}

score_matrix <- as.matrix(wader_1km[, species_columns])

if (any(!is.finite(score_matrix))) {
  stop("One or more wader scores are missing or non-finite.")
}

if (any(score_matrix < 1 | score_matrix > 5 | score_matrix %% 1 != 0)) {
  stop("Wader scores must be integer categories from 1 to 5.")
}

# Convert the two-letter 100 km OS National Grid square to its lower-left
# easting and northing. The National Grid omits the letter I.
os_100km_origin <- function(grid_letters) {
  first_letter <- match(substr(grid_letters, 1, 1), LETTERS) - 1L
  second_letter <- match(substr(grid_letters, 2, 2), LETTERS) - 1L

  first_letter <- first_letter - as.integer(first_letter > 7)
  second_letter <- second_letter - as.integer(second_letter > 7)

  e100km <- ((first_letter - 2) %% 5) * 5 + (second_letter %% 5)
  n100km <- 19 - (first_letter %/% 5) * 5 - (second_letter %/% 5)

  tibble(
    easting_origin = e100km * 100000,
    northing_origin = n100km * 100000
  )
}

grid_reference <- toupper(trimws(wader_1km$onekmref))
grid_letters <- substr(grid_reference, 1, 2)
grid_digits <- substr(grid_reference, 3, 6)
origins <- os_100km_origin(grid_letters)

easting_1km <- origins$easting_origin +
  as.integer(substr(grid_digits, 1, 2)) * 1000
northing_1km <- origins$northing_origin +
  as.integer(substr(grid_digits, 3, 4)) * 1000

# Tetrads are aligned to the 2 km National Grid. The DINTY tetrad letters
# run south-to-north within each 2 km column, omitting O.
tetrad_letters <- strsplit("ABCDEFGHIJKLMNPQRSTUVWXYZ", "")[[1]]
easting_within_10km <- as.integer(substr(grid_digits, 2, 2))
northing_within_10km <- as.integer(substr(grid_digits, 4, 4))
tetrad_column <- easting_within_10km %/% 2
tetrad_row <- northing_within_10km %/% 2
tetrad_letter <- tetrad_letters[tetrad_column * 5 + tetrad_row + 1]
tetrad_id <- paste0(
  grid_letters,
  substr(grid_digits, 1, 1),
  substr(grid_digits, 3, 3),
  tetrad_letter
)

rescaled_scores <- 100 * (score_matrix - 1) / 4

wader_1km_processed <- tibble(
  onekmref = grid_reference,
  tetrad_id = tetrad_id,
  tetrad_easting = (easting_1km %/% 2000) * 2000 + 1000,
  tetrad_northing = (northing_1km %/% 2000) * 2000 + 1000,
  curlew_index_1km = rescaled_scores[, "cu"],
  farmland_wader_index_1km = rowMeans(
    rescaled_scores[, farmland_wader_columns, drop = FALSE]
  ),
  all_wader_index_1km = rowMeans(
    rescaled_scores[, all_wader_columns, drop = FALSE]
  )
)

wader_tetrad_scores <- wader_1km_processed |>
  group_by(tetrad_id, tetrad_easting, tetrad_northing) |>
  summarise(
    n_1km_squares = n(),
    curlew_index = mean(curlew_index_1km),
    farmland_wader_index = mean(farmland_wader_index_1km),
    all_wader_index = mean(all_wader_index_1km),
    .groups = "drop"
  ) |>
  arrange(tetrad_id)

if (any(wader_tetrad_scores$n_1km_squares > 4)) {
  stop("At least one tetrad contains more than four 1 km squares.")
}

make_tetrad_raster <- function(values, output_path) {
  template <- terra::rast(
    xmin = min(wader_tetrad_scores$tetrad_easting) - 1000,
    xmax = max(wader_tetrad_scores$tetrad_easting) + 1000,
    ymin = min(wader_tetrad_scores$tetrad_northing) - 1000,
    ymax = max(wader_tetrad_scores$tetrad_northing) + 1000,
    resolution = 2000,
    crs = "EPSG:27700"
  )

  output <- template
  output[] <- NA_real_
  cells <- terra::cellFromXY(
    output,
    cbind(
      wader_tetrad_scores$tetrad_easting,
      wader_tetrad_scores$tetrad_northing
    )
  )
  output[cells] <- values

  output_3857 <- terra::project(
    output,
    "EPSG:3857",
    method = "bilinear",
    res = 2000
  )

  terra::writeRaster(
    output_3857,
    output_path,
    overwrite = TRUE,
    datatype = "FLT4S",
    gdal = c("COMPRESS=DEFLATE", "PREDICTOR=3", "TILED=YES")
  )

  invisible(output_path)
}

curlew_raster_path <- file.path(output_dir, "curlew_index_2km_3857.tif")
farmland_wader_raster_path <- file.path(
  output_dir,
  "farmland_wader_index_2km_3857.tif"
)
wader_raster_path <- file.path(output_dir, "all_wader_index_2km_3857.tif")

make_tetrad_raster(wader_tetrad_scores$curlew_index, curlew_raster_path)
make_tetrad_raster(
  wader_tetrad_scores$farmland_wader_index,
  farmland_wader_raster_path
)
make_tetrad_raster(wader_tetrad_scores$all_wader_index, wader_raster_path)

readr::write_csv(
  wader_tetrad_scores,
  file.path(output_dir, "wader_comparison_tetrad_scores.csv")
)

wader_comparison_lookup <- tibble(
  layer_id = c(
    "curlew_index",
    "farmland_wader_index",
    "all_wader_index"
  ),
  layer_label = c(
    "Curlew index",
    "Farmland wader index",
    "All-wader index"
  ),
  legend_title = c(
    "Curlew index",
    "Farmland wader index",
    "All-wader index"
  ),
  minimum = 0,
  maximum = 100,
  raster_rel_path = file.path(
    "dj_data",
    "checked_inputs",
    "shiny_preprocessed",
    "wader_comparison",
    c(
      "curlew_index_2km_3857.tif",
      "farmland_wader_index_2km_3857.tif",
      "all_wader_index_2km_3857.tif"
    )
  ),
  source_file = basename(input_path),
  aggregation = c(
    "Mean rescaled Curlew score across available 1 km squares",
    paste(
      "Equal-weight mean rescaled score for Curlew, Redshank,",
      "Oystercatcher, Snipe and Lapwing across available 1 km squares"
    ),
    paste(
      "Equal-weight mean rescaled score across all ten wader species and",
      "available 1 km squares"
    )
  )
)

saveRDS(
  wader_comparison_lookup,
  file.path(preprocessed_dir, "wader_comparison_lookup.rds"),
  compress = FALSE
)

# ------------------------------------------------------------
# Current-climate woodland-bird indices
# ------------------------------------------------------------

management_lookup_path <- file.path(
  preprocessed_dir,
  "management_raster_lookup.rds"
)

if (!file.exists(management_lookup_path)) {
  stop(
    "Cannot create woodland-bird indices because this file is missing: ",
    management_lookup_path,
    "\nRun the woodland-scenario preprocessing before this script."
  )
}

management_lookup <- readRDS(management_lookup_path)

required_management_columns <- c(
  "species", "climate_id", "scenario_id", "scenario_label",
  "baseline_q95_reference", "raster_rel_path",
  "absolute_change_raster_rel_path"
)
missing_management_columns <- setdiff(
  required_management_columns,
  names(management_lookup)
)

if (length(missing_management_columns) > 0) {
  stop(
    "management_raster_lookup.rds is missing columns: ",
    paste(missing_management_columns, collapse = ", ")
  )
}

woodland_index_members <- list(
  declining_woodland_bird_index = c(
    "BF", "SF", "RT", "MT", "ST", "WO", "WW", "GW", "TP"
  ),
  shrub_favouring_bird_index = c("BF", "WW", "GW", "TP"),
  mature_woodland_bird_index = c("SF", "RT", "MT", "ST", "WO")
)

woodland_index_labels <- c(
  declining_woodland_bird_index = "Declining woodland bird index",
  shrub_favouring_bird_index = "Shrub-favouring bird index",
  mature_woodland_bird_index = "Mature woodland bird index"
)

current_scenario_order <- c(
  "baseline",
  "broadleaved_expansion",
  "conifer_expansion",
  "scattered_regeneration",
  "ancient_type_expansion"
)

woodland_index_output_dir <- file.path(
  preprocessed_dir,
  "woodland_bird_indices"
)
dir.create(
  woodland_index_output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

current_management_lookup <- management_lookup |>
  filter(
    climate_id == "current",
    scenario_id %in% current_scenario_order
  )

make_standardised_index_raster <- function(index_id, scenario_id) {
  if (isTRUE(
    length(index_id) != 1L | length(scenario_id) != 1L
  )) {
    stop(
      "Internal index error: expected one index and one scenario, received ",
      length(index_id), " and ", length(scenario_id), "."
    )
  }

  message("Preparing ", index_id, " / ", scenario_id)
  members <- woodland_index_members[[index_id]]
  rows <- current_management_lookup |>
    filter(
      species %in% members,
      .data$scenario_id == .env$scenario_id
    ) |>
    mutate(member_order = match(species, members)) |>
    arrange(member_order)

  missing_members <- setdiff(members, rows$species)
  duplicated_members <- rows$species[duplicated(rows$species)]

  invalid_members <-
    isTRUE(length(missing_members) > 0) |
    isTRUE(length(duplicated_members) > 0)

  if (isTRUE(invalid_members)) {
    stop(
      "Cannot create ", index_id, " / ", scenario_id,
      ". Missing species: ",
      paste(missing_members, collapse = ", "),
      "; duplicated species: ",
      paste(unique(duplicated_members), collapse = ", ")
    )
  }

  references <- as.numeric(rows$baseline_q95_reference)
  if (any(!is.finite(references) | references <= 0)) {
    stop("Invalid species baseline reference for ", index_id)
  }

  baseline_rows <- current_management_lookup |>
    filter(
      species %in% members,
      scenario_id == "baseline"
    ) |>
    mutate(member_order = match(species, members)) |>
    arrange(member_order)

  if (!identical(as.character(baseline_rows$species), as.character(rows$species))) {
    stop("Cannot align baseline and scenario species for ", index_id)
  }

  baseline_raster_paths <- file.path(
    deployment_dir,
    baseline_rows$raster_rel_path
  )
  change_raster_paths <- if (
    identical(as.character(scenario_id), "baseline")
  ) {
    character(0)
  } else {
    file.path(deployment_dir, rows$absolute_change_raster_rel_path)
  }

  required_raster_paths <- c(baseline_raster_paths, change_raster_paths)
  missing_rasters <- required_raster_paths[
    is.na(required_raster_paths) |
      required_raster_paths == "" |
      !file.exists(required_raster_paths)
  ]
  if (length(missing_rasters) > 0) {
    stop(
      "Woodland-index source rasters are missing:\n",
      paste(missing_rasters, collapse = "\n")
    )
  }

  baseline_rasters <- lapply(baseline_raster_paths, terra::rast)

  source_rasters <- if (
    identical(as.character(scenario_id), "baseline")
  ) {
    baseline_rasters
  } else {
    change_rasters <- lapply(change_raster_paths, terra::rast)
    Map(
      function(baseline_raster, change_raster) {
        baseline_raster + change_raster
      },
      baseline_rasters,
      change_rasters
    )
  }
  names(source_rasters) <- rows$species

  valid_cell_counts <- vapply(
    source_rasters,
    function(raster) {
      as.numeric(terra::global(
        !is.na(raster),
        fun = "sum",
        na.rm = TRUE
      )[[1]])
    },
    numeric(1)
  )

  empty_species <- names(valid_cell_counts)[
    !is.finite(valid_cell_counts) | valid_cell_counts <= 0
  ]

  if (isTRUE(length(empty_species) > 0L)) {
    stop(
      "The following source rasters contain no usable cells for ",
      index_id, " / ", scenario_id, ": ",
      paste(empty_species, collapse = ", ")
    )
  }
  geometry_matches <- vapply(
    source_rasters[-1],
    function(candidate) {
      isTRUE(terra::compareGeom(
        source_rasters[[1]],
        candidate,
        stopOnError = FALSE
      ))
    },
    logical(1)
  )

  if (isTRUE(any(!geometry_matches))) {
    stop("Source rasters are not aligned for ", index_id, " / ", scenario_id)
  }

  standardised_rasters <- Map(
    function(raster, reference) raster / reference,
    source_rasters,
    references
  )

  # Calculate the mean from the species with a valid value in each cell.
  # Reprojected raster edges and species-specific missing cells should not
  # turn an otherwise usable tetrad into NA for the complete index.
  index_sum <- terra::ifel(
    is.na(standardised_rasters[[1]]),
    0,
    standardised_rasters[[1]]
  )
  valid_species_count <- terra::ifel(
    is.na(standardised_rasters[[1]]),
    0,
    1
  )

  if (isTRUE(length(standardised_rasters) > 1L)) {
    for (raster_index in seq.int(2L, length(standardised_rasters))) {
      current_raster <- standardised_rasters[[raster_index]]
      index_sum <- index_sum + terra::ifel(
        is.na(current_raster),
        0,
        current_raster
      )
      valid_species_count <- valid_species_count + terra::ifel(
        is.na(current_raster),
        0,
        1
      )
    }
  }

  terra::ifel(
    valid_species_count > 0,
    index_sum / valid_species_count,
    NA_real_
  )
}

woodland_index_lookup_rows <- list()
lookup_index <- 0L

for (index_id in names(woodland_index_members)) {
  baseline_index <- make_standardised_index_raster(index_id, "baseline")
  baseline_values <- terra::values(baseline_index, mat = FALSE)
  finite_baseline_values <- baseline_values[
    is.finite(baseline_values) & baseline_values >= 0
  ]

  if (length(finite_baseline_values) == 0L) {
    stop(
      "The combined baseline contains no finite non-negative values for ",
      index_id, "."
    )
  }

  baseline_display_maximum <- as.numeric(stats::quantile(
    finite_baseline_values,
    probabilities = 0.99,
    na.rm = FALSE,
    names = FALSE
  ))

  if (
    length(baseline_display_maximum) != 1L |
      !all(is.finite(baseline_display_maximum)) |
      !all(baseline_display_maximum > 0)
  ) {
    baseline_display_maximum <- max(finite_baseline_values)
  }

  if (!isTRUE(
    length(baseline_display_maximum) == 1L &
      is.finite(baseline_display_maximum) &
      baseline_display_maximum > 0
  )) {
    stop(
      "Baseline values are all zero for ", index_id,
      "; a relative-abundance display scale cannot be created."
    )
  }

  for (scenario_id in current_scenario_order) {
    if (length(scenario_id) != 1L) {
      stop("Internal scenario loop error: scenario_id is not scalar.")
    }

    scenario_label <- current_management_lookup |>
      filter(.data$scenario_id == .env$scenario_id) |>
      distinct(scenario_label) |>
      pull(scenario_label)

    if (length(scenario_label) != 1) {
      stop("Cannot resolve scenario label for ", scenario_id)
    }

    if (identical(as.character(scenario_id), "baseline")) {
      output_raster <- baseline_index
      map_kind <- "baseline_abundance"
      map_label <- paste(
        woodland_index_labels[[index_id]],
        "— Current baseline"
      )
      legend_title <- "Relative abundance index"
      minimum <- 0
      maximum <- baseline_display_maximum
    } else {
      scenario_index <- make_standardised_index_raster(index_id, scenario_id)
      output_raster <- 100 * (scenario_index - baseline_index)
      map_kind <- "scenario_change"
      map_label <- paste(
        woodland_index_labels[[index_id]],
        "—", scenario_label
      )
      legend_title <- "Change relative to typical high abundance (%)"
      minimum <- -50
      maximum <- 50
    }

    output_filename <- paste0(index_id, "__", scenario_id, ".tif")
    output_path <- file.path(woodland_index_output_dir, output_filename)

    terra::writeRaster(
      output_raster,
      output_path,
      overwrite = TRUE,
      datatype = "FLT4S",
      gdal = c("COMPRESS=DEFLATE", "PREDICTOR=3", "TILED=YES")
    )

    lookup_index <- lookup_index + 1L
    woodland_index_lookup_rows[[lookup_index]] <- tibble(
      index_id = index_id,
      index_label = woodland_index_labels[[index_id]],
      scenario_id = scenario_id,
      scenario_label = scenario_label,
      map_kind = map_kind,
      map_label = map_label,
      legend_title = legend_title,
      minimum = minimum,
      maximum = maximum,
      constituent_species = paste(
        woodland_index_members[[index_id]],
        collapse = ","
      ),
      climate_id = "current",
      raster_rel_path = file.path(
        "dj_data",
        "checked_inputs",
        "shiny_preprocessed",
        "woodland_bird_indices",
        output_filename
      )
    )
  }
}

woodland_index_lookup <- bind_rows(woodland_index_lookup_rows) |>
  mutate(
    index_order = match(index_id, names(woodland_index_members)),
    scenario_order = match(scenario_id, current_scenario_order)
  ) |>
  arrange(index_order, scenario_order) |>
  select(-index_order, -scenario_order)

saveRDS(
  woodland_index_lookup,
  file.path(preprocessed_dir, "woodland_bird_index_lookup.rds"),
  compress = FALSE
)

readr::write_csv(
  woodland_index_lookup,
  file.path(preprocessed_dir, "woodland_bird_index_lookup.csv")
)

message("Wader and woodland-bird index preprocessing complete.")
message("Tetrads: ", format(nrow(wader_tetrad_scores), big.mark = ","))
message("Outputs: ", output_dir)
