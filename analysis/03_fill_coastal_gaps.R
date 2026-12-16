# ============================================================
# 03_fill_coastal_gaps.R
#
# Follow-on to:
#   02_add_climate_and_elevation.R
#
# Script 05c correctly leaves a small number of coastal/island tetrads as NA
# when no valid 30-arcsecond raster cell intersects their 2 x 2 km polygon.
# This script repairs only those unresolved breeding-bird tetrads by using the
# nearest valid land-cell values within a strict maximum distance.
#
# It then:
#   - rebuilds the climate-analogue counts and maps;
#   - checks every breeding-bird tetrad for missing model variables;
#   - checks that missing climate values have not become zeros;
#   - writes a complete model-ready environmental RDS; and
#   - writes a full audit table of fallback values and distances.
#
# Script 05c must have been run first. It is not necessary to rerun 05c before
# running this script if its output files already exist.
# ============================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(sf)
  library(terra)
  library(tibble)
  library(tidyr)
  library(ggplot2)
})

options(scipen = 999, timeout = max(3600, getOption("timeout")))

project_dir <- Sys.getenv("WO_DATA_DIR", "model_data")

output_dir <- file.path(
  project_dir,
  "dj_data",
  "checked_inputs",
  "March_July_climate_ssp245"
)

incomplete_model_rds <- file.path(
  output_dir,
  "2km_res_combined_data_March_July_climate_corrected.rds"
)

unresolved_input_csv <- file.path(
  output_dir,
  "unresolved_breeding_bird_tetrads.csv"
)

breeding_climate_raster_path <- file.path(
  output_dir,
  "WorldClim_EC-Earth3-Veg_ssp245_March_July_2021_2040_2061_2080.tif"
)

bird_input_path <- file.path(
  project_dir,
  "data/raw/bird/Woodland_bird_atlas_data.rds"
)

elevation_download_dir <- file.path(
  project_dir,
  "dj_data",
  "raw_climate",
  "elevation_30s_GBR"
)

complete_model_rds <- file.path(
  output_dir,
  "2km_res_combined_data_March_July_climate_corrected_complete.rds"
)

# A fallback farther than this is rejected rather than silently accepted.
maximum_fallback_distance_m <- 10000

required_inputs <- c(
  incomplete_model_rds,
  unresolved_input_csv,
  breeding_climate_raster_path,
  bird_input_path
)

missing_inputs <- required_inputs[!file.exists(required_inputs)]

if (length(missing_inputs) > 0) {
  stop(
    "Run script 05c first. The following required files are missing:\n",
    paste(missing_inputs, collapse = "\n")
  )
}

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(elevation_download_dir, recursive = TRUE, showWarnings = FALSE)

message("Reading the incomplete 05c output and unresolved-tetrad list...")

model_data <- readRDS(incomplete_model_rds)
if (inherits(model_data, "sf")) model_data <- sf::st_drop_geometry(model_data)

unresolved_input <- readr::read_csv(
  unresolved_input_csv,
  show_col_types = FALSE
) |>
  mutate(tetrad_id = trimws(as.character(tetrad_id))) |>
  distinct(tetrad_id, .keep_all = TRUE)

if (nrow(unresolved_input) == 0) {
  stop(
    "The unresolved-tetrad file contains no rows. Script 05d is not needed."
  )
}

required_model_columns <- c(
  "tetrad_id", "easting", "northing",
  "temp_breed_21", "precip_breed_21",
  "temp_breed_61", "precip_breed_61",
  "temp_21", "precip_21", "temp_61", "precip_61",
  "elevation", "elevation_original", "elevation_repair_30s",
  "invalid_original_environment"
)

missing_model_columns <- setdiff(required_model_columns, names(model_data))

if (length(missing_model_columns) > 0) {
  stop(
    "The script 05c output is missing required columns: ",
    paste(missing_model_columns, collapse = ", ")
  )
}

model_data <- model_data |>
  mutate(
    tetrad_id = trimws(as.character(tetrad_id)),
    easting = as.numeric(easting),
    northing = as.numeric(northing)
  )

if (anyDuplicated(model_data$tetrad_id)) {
  stop("The model dataset contains duplicate tetrad IDs.")
}

missing_unresolved_ids <- setdiff(
  unresolved_input$tetrad_id,
  model_data$tetrad_id
)

if (length(missing_unresolved_ids) > 0) {
  stop(
    "Some unresolved IDs are absent from the model dataset: ",
    paste(missing_unresolved_ids, collapse = ", ")
  )
}

make_tetrad_square <- function(easting, northing) {
  sf::st_polygon(list(matrix(
    c(
      easting - 1000, northing - 1000,
      easting + 1000, northing - 1000,
      easting + 1000, northing + 1000,
      easting - 1000, northing + 1000,
      easting - 1000, northing - 1000
    ),
    ncol = 2,
    byrow = TRUE
  )))
}

unresolved_centres <- model_data |>
  semi_join(
    unresolved_input |>
      select(tetrad_id),
    by = "tetrad_id"
  ) |>
  select(tetrad_id, easting, northing)

if (any(!is.finite(unresolved_centres$easting)) ||
    any(!is.finite(unresolved_centres$northing))) {
  stop("At least one unresolved tetrad lacks usable British National Grid coordinates.")
}

unresolved_sf <- sf::st_sf(
  unresolved_centres,
  geometry = sf::st_sfc(
    Map(
      make_tetrad_square,
      unresolved_centres$easting,
      unresolved_centres$northing
    ),
    crs = 27700
  )
)

# Find the nearest raster cell that has finite values in every supplied layer.
# Distances are measured from the complete 2 x 2 km tetrad polygon, not merely
# from its centre. A distance of zero means the valid cell centre is inside the
# tetrad even though exact polygon extraction yielded no valid weighted value.
nearest_complete_raster_cells <- function(
    target_polygons_bng,
    raster,
    maximum_distance_m,
    source_label
) {
  if (terra::nlyr(raster) < 1) stop("No raster layers supplied for ", source_label)

  layer_names <- names(raster)

  if (any(is.na(layer_names)) || any(layer_names == "")) {
    stop("Every raster layer must have a name for ", source_label)
  }

  raster_crs <- sf::st_crs(terra::crs(raster))

  if (is.na(raster_crs)) {
    stop("The raster has no valid coordinate reference system: ", source_label)
  }

  results <- vector("list", nrow(target_polygons_bng))

  for (i in seq_len(nrow(target_polygons_bng))) {
    target <- target_polygons_bng[i, ]
    search_area_bng <- sf::st_buffer(target, dist = maximum_distance_m)
    search_area_raster_crs <- sf::st_transform(search_area_bng, raster_crs)
    search_bbox <- sf::st_bbox(search_area_raster_crs)

    search_extent <- terra::ext(
      as.numeric(search_bbox[["xmin"]]),
      as.numeric(search_bbox[["xmax"]]),
      as.numeric(search_bbox[["ymin"]]),
      as.numeric(search_bbox[["ymax"]])
    )

    search_raster <- terra::crop(raster, search_extent)

    candidates <- as.data.frame(
      search_raster,
      xy = TRUE,
      na.rm = FALSE
    ) |>
      filter(if_all(all_of(layer_names), is.finite))

    if (nrow(candidates) == 0) {
      results[[i]] <- tibble(
        tetrad_id = target$tetrad_id,
        source = source_label,
        fallback_distance_m = NA_real_,
        source_x = NA_real_,
        source_y = NA_real_
      )
      for (layer_name in layer_names) {
        results[[i]][[layer_name]] <- NA_real_
      }
      next
    }

    candidate_points <- sf::st_as_sf(
      candidates,
      coords = c("x", "y"),
      crs = raster_crs,
      remove = FALSE
    ) |>
      sf::st_transform(27700)

    distances_m <- as.numeric(
      sf::st_distance(candidate_points, target, by_element = FALSE)[, 1]
    )

    nearest_index <- which.min(distances_m)
    nearest_distance_m <- distances_m[[nearest_index]]

    result <- tibble(
      tetrad_id = target$tetrad_id,
      source = source_label,
      fallback_distance_m = nearest_distance_m,
      source_x = candidates$x[[nearest_index]],
      source_y = candidates$y[[nearest_index]]
    )

    for (layer_name in layer_names) {
      result[[layer_name]] <- as.numeric(
        candidates[[layer_name]][[nearest_index]]
      )
    }

    if (!is.finite(nearest_distance_m) ||
        nearest_distance_m > maximum_distance_m) {
      result[layer_names] <- NA_real_
    }

    results[[i]] <- result

    message(
      "  ", source_label, ": ", target$tetrad_id,
      " -> nearest complete land cell ",
      format(round(nearest_distance_m), big.mark = ",", scientific = FALSE),
      " m from tetrad"
    )
  }

  bind_rows(results)
}

message("Loading the saved four-layer March-July climate raster...")

breeding_climate_raster <- terra::rast(breeding_climate_raster_path)

expected_climate_layers <- c(
  "temp_breed_21", "precip_breed_21",
  "temp_breed_61", "precip_breed_61"
)

if (!identical(names(breeding_climate_raster), expected_climate_layers)) {
  stop(
    "Unexpected climate raster layer names. Found: ",
    paste(names(breeding_climate_raster), collapse = ", "),
    "; expected: ", paste(expected_climate_layers, collapse = ", ")
  )
}

message(
  "Finding nearest complete climate cells for ",
  nrow(unresolved_sf), " unresolved breeding-bird tetrads..."
)

climate_fallbacks <- nearest_complete_raster_cells(
  target_polygons_bng = unresolved_sf,
  raster = breeding_climate_raster,
  maximum_distance_m = maximum_fallback_distance_m,
  source_label = "WorldClim March-July climate"
) |>
  rename(
    climate_fallback_distance_m = fallback_distance_m,
    climate_source_x = source_x,
    climate_source_y = source_y
  )

failed_climate_fallbacks <- climate_fallbacks |>
  filter(
    !is.finite(climate_fallback_distance_m) |
      climate_fallback_distance_m > maximum_fallback_distance_m |
      if_any(all_of(expected_climate_layers), ~ !is.finite(.x))
  )

if (nrow(failed_climate_fallbacks) > 0) {
  write_csv(
    failed_climate_fallbacks,
    file.path(output_dir, "failed_coastal_climate_fallbacks.csv")
  )
  stop(
    nrow(failed_climate_fallbacks),
    " tetrads have no complete climate cell within ",
    maximum_fallback_distance_m / 1000,
    " km. Inspect failed_coastal_climate_fallbacks.csv."
  )
}

if (!requireNamespace("geodata", quietly = TRUE)) {
  stop(
    "Package 'geodata' is required for the remaining elevation repairs. ",
    "Install it with install.packages('geodata')."
  )
}

message("Loading the cached 30-second Great Britain elevation raster...")

elevation_raster <- geodata::elevation_30s(
  country = "GBR",
  path = elevation_download_dir,
  mask = TRUE
)

if (!inherits(elevation_raster, "SpatRaster")) {
  elevation_raster <- terra::rast(elevation_raster)
}

if (terra::nlyr(elevation_raster) != 1) {
  stop("Expected one elevation layer; found ", terra::nlyr(elevation_raster))
}

names(elevation_raster) <- "elevation_nearest_land_30s"

elevation_targets <- unresolved_sf |>
  semi_join(
    model_data |>
      filter(
        .data$tetrad_id %in% unresolved_input$tetrad_id,
        .data$invalid_original_environment,
        !is.finite(.data$elevation_repair_30s)
      ) |>
      select(tetrad_id),
    by = "tetrad_id"
  )

if (nrow(elevation_targets) > 0) {
  message(
    "Finding nearest valid elevation cells for ",
    nrow(elevation_targets), " tetrads..."
  )

  elevation_fallbacks <- nearest_complete_raster_cells(
    target_polygons_bng = elevation_targets,
    raster = elevation_raster,
    maximum_distance_m = maximum_fallback_distance_m,
    source_label = "30-second elevation"
  ) |>
    rename(
      elevation_fallback_distance_m = fallback_distance_m,
      elevation_source_x = source_x,
      elevation_source_y = source_y
    )
} else {
  elevation_fallbacks <- tibble(
    tetrad_id = character(),
    source = character(),
    elevation_fallback_distance_m = numeric(),
    elevation_source_x = numeric(),
    elevation_source_y = numeric(),
    elevation_nearest_land_30s = numeric()
  )
}

failed_elevation_fallbacks <- elevation_fallbacks |>
  filter(
    !is.finite(elevation_fallback_distance_m) |
      elevation_fallback_distance_m > maximum_fallback_distance_m |
      !is.finite(elevation_nearest_land_30s)
  )

if (nrow(failed_elevation_fallbacks) > 0) {
  write_csv(
    failed_elevation_fallbacks,
    file.path(output_dir, "failed_coastal_elevation_fallbacks.csv")
  )
  stop(
    nrow(failed_elevation_fallbacks),
    " tetrads have no valid elevation cell within ",
    maximum_fallback_distance_m / 1000,
    " km. Inspect failed_coastal_elevation_fallbacks.csv."
  )
}

# Preserve any pre-existing audit columns if this script is rerun.
model_data <- model_data |>
  select(
    -any_of(c(
      "nearest_land_climate_fallback",
      "climate_fallback_distance_m",
      "climate_source_x", "climate_source_y",
      "nearest_land_elevation_fallback",
      "elevation_fallback_distance_m",
      "elevation_source_x", "elevation_source_y",
      "elevation_nearest_land_30s"
    ))
  ) |>
  left_join(
    climate_fallbacks |>
      select(
        tetrad_id,
        climate_fallback_distance_m,
        climate_source_x,
        climate_source_y,
        all_of(expected_climate_layers)
      ) |>
      rename_with(
        ~ paste0(.x, "_nearest_land"),
        all_of(expected_climate_layers)
      ),
    by = "tetrad_id"
  ) |>
  left_join(
    elevation_fallbacks |>
      select(
        tetrad_id,
        elevation_fallback_distance_m,
        elevation_source_x,
        elevation_source_y,
        elevation_nearest_land_30s
      ),
    by = "tetrad_id"
  ) |>
  mutate(
    nearest_land_climate_fallback =
      tetrad_id %in% climate_fallbacks$tetrad_id,
    nearest_land_elevation_fallback =
      tetrad_id %in% elevation_fallbacks$tetrad_id,
    temp_breed_21 = coalesce(
      temp_breed_21,
      temp_breed_21_nearest_land
    ),
    precip_breed_21 = coalesce(
      precip_breed_21,
      precip_breed_21_nearest_land
    ),
    temp_breed_61 = coalesce(
      temp_breed_61,
      temp_breed_61_nearest_land
    ),
    precip_breed_61 = coalesce(
      precip_breed_61,
      precip_breed_61_nearest_land
    ),
    elevation_repair_30s = coalesce(
      elevation_repair_30s,
      elevation_nearest_land_30s
    ),
    elevation = if_else(
      invalid_original_environment & is.finite(elevation_repair_30s),
      elevation_repair_30s,
      elevation_original
    ),
    temp_breed_change = temp_breed_61 - temp_breed_21,
    precip_breed_change = precip_breed_61 - precip_breed_21,
    # Existing GAM scripts use these model-facing names.
    temp_21 = temp_breed_21,
    precip_21 = precip_breed_21,
    temp_61 = temp_breed_61,
    precip_61 = precip_breed_61
  ) |>
  select(
    -ends_with("_nearest_land"),
    -elevation_nearest_land_30s
  )

# ------------------------------------------------------------
# Rebuild climate-analogue counts using the completed climate data
# ------------------------------------------------------------
temperature_bin_width <- 0.25
precipitation_bin_width <- 25

bin_climate <- function(value, width) {
  if_else(
    is.finite(value),
    floor(value / width) * width,
    NA_real_
  )
}

current_climate_bins <- model_data |>
  transmute(
    temp_bin = bin_climate(temp_breed_21, temperature_bin_width),
    precip_bin = bin_climate(precip_breed_21, precipitation_bin_width)
  )

future_climate_bins <- model_data |>
  transmute(
    tetrad_id,
    easting,
    northing,
    temp_breed_61,
    precip_breed_61,
    temp_bin = bin_climate(temp_breed_61, temperature_bin_width),
    precip_bin = bin_climate(precip_breed_61, precipitation_bin_width)
  )

current_temperature_counts <- current_climate_bins |>
  filter(is.finite(temp_bin)) |>
  count(temp_bin, name = "current_temperature_analogue_tetrads")

current_precipitation_counts <- current_climate_bins |>
  filter(is.finite(precip_bin)) |>
  count(precip_bin, name = "current_precipitation_analogue_tetrads")

current_joint_counts <- current_climate_bins |>
  filter(is.finite(temp_bin), is.finite(precip_bin)) |>
  count(
    temp_bin,
    precip_bin,
    name = "current_joint_climate_analogue_tetrads"
  )

climate_analogue_by_tetrad <- future_climate_bins |>
  left_join(current_temperature_counts, by = "temp_bin") |>
  left_join(current_precipitation_counts, by = "precip_bin") |>
  left_join(current_joint_counts, by = c("temp_bin", "precip_bin")) |>
  mutate(
    current_temperature_analogue_tetrads = if_else(
      is.finite(temp_bin),
      replace_na(current_temperature_analogue_tetrads, 0L),
      NA_integer_
    ),
    current_precipitation_analogue_tetrads = if_else(
      is.finite(precip_bin),
      replace_na(current_precipitation_analogue_tetrads, 0L),
      NA_integer_
    ),
    current_joint_climate_analogue_tetrads = if_else(
      is.finite(temp_bin) & is.finite(precip_bin),
      replace_na(current_joint_climate_analogue_tetrads, 0L),
      NA_integer_
    )
  )

model_data <- model_data |>
  select(
    -any_of(c(
      "current_temperature_analogue_tetrads",
      "current_precipitation_analogue_tetrads",
      "current_joint_climate_analogue_tetrads"
    ))
  ) |>
  left_join(
    climate_analogue_by_tetrad |>
      select(
        tetrad_id,
        current_temperature_analogue_tetrads,
        current_precipitation_analogue_tetrads,
        current_joint_climate_analogue_tetrads
      ),
    by = "tetrad_id"
  )

analogue_breaks <- function(values) {
  maximum <- max(values, na.rm = TRUE)
  candidates <- c(
    0, 1, 5, 10, 25, 50, 100, 250, 500,
    1000, 2500, 5000, 10000
  )
  breaks <- candidates[candidates <= maximum]
  if (length(breaks) == 0 || !0 %in% breaks) breaks <- c(0, breaks)
  unique(c(breaks, ceiling(maximum)))
}

make_analogue_map <- function(data, count_column, title, output_filename) {
  plot_data <- data |>
    filter(
      is.finite(easting),
      is.finite(northing),
      !is.na(.data[[count_column]])
    ) |>
    mutate(display_count = log10(.data[[count_column]] + 1))

  if (nrow(plot_data) == 0) {
    stop("No finite analogue-count values are available for ", count_column)
  }

  raw_breaks <- analogue_breaks(plot_data[[count_column]])

  map <- ggplot(
    plot_data,
    aes(x = easting, y = northing, fill = display_count)
  ) +
    geom_tile(width = 2000, height = 2000) +
    coord_equal(expand = FALSE) +
    scale_fill_gradientn(
      colours = c(
        "#8B0000", "#D7301F", "#FEC44F",
        "#D9F0A3", "#78C679", "#238443", "#004529"
      ),
      breaks = log10(raw_breaks + 1),
      labels = format(raw_breaks, big.mark = ",", scientific = FALSE),
      name = "Current-climate\nanalogue tetrads",
      na.value = "transparent"
    ) +
    labs(
      title = title,
      subtitle = paste(
        "Number of 2021-2040 tetrads in the same climate bin as each",
        "tetrad's projected 2061-2080 March-July climate"
      ),
      caption = paste0(
        "Bins: ", temperature_bin_width, " degrees C and/or ",
        precipitation_bin_width,
        " mm. Red indicates few or no present-day analogues."
      )
    ) +
    theme_void(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", size = 15),
      plot.subtitle = element_text(size = 11),
      plot.caption = element_text(size = 9, hjust = 0),
      legend.position = "right"
    )

  ggsave(
    file.path(output_dir, output_filename),
    map,
    width = 8.5,
    height = 11,
    units = "in",
    dpi = 400,
    bg = "white"
  )
}

message("Rebuilding the three climate-analogue maps...")

make_analogue_map(
  climate_analogue_by_tetrad,
  "current_temperature_analogue_tetrads",
  "Representation of projected March-July temperature",
  "March_July_future_temperature_current_analogue_count.png"
)

make_analogue_map(
  climate_analogue_by_tetrad,
  "current_precipitation_analogue_tetrads",
  "Representation of projected March-July precipitation",
  "March_July_future_precipitation_current_analogue_count.png"
)

make_analogue_map(
  climate_analogue_by_tetrad,
  "current_joint_climate_analogue_tetrads",
  "Representation of projected March-July climate",
  "March_July_future_joint_climate_current_analogue_count.png"
)

# ------------------------------------------------------------
# Final validation across all breeding-bird tetrads
# ------------------------------------------------------------
bird_data <- readRDS(bird_input_path)
if (inherits(bird_data, "sf")) bird_data <- sf::st_drop_geometry(bird_data)

if (all(c("tenkm", "tetlet") %in% names(bird_data))) {
  bird_data$tetrad_id_check <- paste0(
    trimws(as.character(bird_data$tenkm)),
    trimws(as.character(bird_data$tetlet))
  )
} else if ("tetrad_id" %in% names(bird_data)) {
  bird_data$tetrad_id_check <- trimws(as.character(bird_data$tetrad_id))
} else if ("tetrad" %in% names(bird_data)) {
  bird_data$tetrad_id_check <- trimws(as.character(bird_data$tetrad))
} else {
  stop("Could not identify the tetrad ID in the bird input.")
}

if ("season" %in% names(bird_data)) {
  bird_data <- bird_data |>
    filter(toupper(trimws(as.character(season))) == "B")
}

breeding_bird_ids <- bird_data |>
  distinct(tetrad_id = tetrad_id_check)

final_bird_validation <- model_data |>
  semi_join(breeding_bird_ids, by = "tetrad_id") |>
  transmute(
    tetrad_id,
    easting,
    northing,
    temp_21,
    precip_21,
    temp_61,
    precip_61,
    elevation,
    nearest_land_climate_fallback,
    climate_fallback_distance_m,
    nearest_land_elevation_fallback,
    elevation_fallback_distance_m,
    complete_corrected_environment = if_all(
      c(temp_21, precip_21, temp_61, precip_61, elevation),
      is.finite
    ),
    invalid_zero_precipitation =
      precip_21 == 0 | precip_61 == 0,
    invalid_zero_climate_pair =
      (temp_21 == 0 & precip_21 == 0) |
      (temp_61 == 0 & precip_61 == 0)
  )

still_unresolved <- final_bird_validation |>
  filter(!complete_corrected_environment)

invalid_zero_bird_tetrads <- final_bird_validation |>
  filter(
    invalid_zero_precipitation |
      invalid_zero_climate_pair
  )

fallback_audit <- unresolved_input |>
  select(
    tetrad_id,
    easting,
    northing,
    invalid_original_environment,
    previous_temp_21 = temp_21,
    previous_precip_21 = precip_21,
    previous_temp_61 = temp_61,
    previous_precip_61 = precip_61,
    previous_elevation = elevation,
    previous_elevation_repair_30s = elevation_repair_30s
  ) |>
  left_join(
    climate_fallbacks |>
      select(-source),
    by = "tetrad_id"
  ) |>
  left_join(
    elevation_fallbacks |>
      select(-source),
    by = "tetrad_id"
  ) |>
  left_join(
    model_data |>
      select(
        tetrad_id,
        final_temp_21 = temp_21,
        final_precip_21 = precip_21,
        final_temp_61 = temp_61,
        final_precip_61 = precip_61,
        final_elevation = elevation
      ),
    by = "tetrad_id"
  )

quality_summary <- tibble(
  measure = c(
    "Unresolved breeding-bird tetrads supplied by script 05c",
    "Tetrads given nearest-land climate values",
    "Maximum climate fallback distance in metres",
    "Median climate fallback distance in metres",
    "Tetrads given nearest-land elevation values",
    "Maximum elevation fallback distance in metres",
    "Median elevation fallback distance in metres",
    "Breeding-bird tetrads still missing a corrected model variable",
    "Breeding-bird tetrads with zero March-July precipitation",
    "Breeding-bird tetrads with a zero temperature-and-precipitation pair"
  ),
  value = c(
    nrow(unresolved_input),
    nrow(climate_fallbacks),
    max(climate_fallbacks$climate_fallback_distance_m, na.rm = TRUE),
    median(climate_fallbacks$climate_fallback_distance_m, na.rm = TRUE),
    nrow(elevation_fallbacks),
    if (nrow(elevation_fallbacks) > 0) {
      max(elevation_fallbacks$elevation_fallback_distance_m, na.rm = TRUE)
    } else {
      NA_real_
    },
    if (nrow(elevation_fallbacks) > 0) {
      median(elevation_fallbacks$elevation_fallback_distance_m, na.rm = TRUE)
    } else {
      NA_real_
    },
    nrow(still_unresolved),
    sum(final_bird_validation$invalid_zero_precipitation, na.rm = TRUE),
    sum(final_bird_validation$invalid_zero_climate_pair, na.rm = TRUE)
  )
)

message("Writing the completed model dataset and audit outputs...")

saveRDS(model_data, complete_model_rds, compress = FALSE)

write_csv(
  model_data |>
    select(
      tetrad_id,
      easting,
      northing,
      temp_breed_21,
      precip_breed_21,
      temp_breed_61,
      precip_breed_61,
      temp_breed_change,
      precip_breed_change,
      elevation,
      elevation_original,
      elevation_repair_30s,
      invalid_original_environment,
      nearest_land_climate_fallback,
      climate_fallback_distance_m,
      nearest_land_elevation_fallback,
      elevation_fallback_distance_m,
      current_temperature_analogue_tetrads,
      current_precipitation_analogue_tetrads,
      current_joint_climate_analogue_tetrads
    ),
  file.path(
    output_dir,
    "March_July_climate_by_tetrad_complete.csv"
  )
)

write_csv(
  fallback_audit,
  file.path(output_dir, "coastal_tetrad_nearest_land_fallback_audit.csv")
)

write_csv(
  quality_summary,
  file.path(output_dir, "March_July_climate_final_quality_summary.csv")
)

write_csv(
  still_unresolved,
  file.path(output_dir, "unresolved_breeding_bird_tetrads_after_fallback.csv")
)

write_csv(
  invalid_zero_bird_tetrads,
  file.path(output_dir, "invalid_zero_climate_breeding_bird_tetrads.csv")
)

write_csv(
  climate_analogue_by_tetrad,
  file.path(output_dir, "March_July_climate_analogue_counts_by_tetrad.csv")
)

saveRDS(
  climate_analogue_by_tetrad,
  file.path(output_dir, "March_July_climate_analogue_counts_by_tetrad.rds"),
  compress = FALSE
)

metadata <- c(
  "Follow-on correction: nearest valid land-cell fallback for unresolved coastal/island breeding-bird tetrads",
  paste0("Maximum permitted fallback distance: ", maximum_fallback_distance_m, " m"),
  "Climate fallback requires all four March-July climate layers to be finite in the same source cell",
  "Distance is measured from the complete 2 x 2 km tetrad polygon to the selected raster-cell centre",
  "Fallback is restricted to tetrads listed as unresolved by script 05c",
  "Other tetrad climate and elevation values are not changed",
  paste0("Input model RDS: ", incomplete_model_rds),
  paste0("Complete model RDS: ", complete_model_rds)
)

writeLines(
  metadata,
  file.path(output_dir, "coastal_tetrad_fallback_metadata.txt")
)

message("\nFinal quality summary")
print(as.data.frame(quality_summary), row.names = FALSE)

if (nrow(still_unresolved) > 0) {
  stop(
    "The output was written, but ", nrow(still_unresolved),
    " breeding-bird tetrads are still incomplete. Inspect ",
    "unresolved_breeding_bird_tetrads_after_fallback.csv before modelling."
  )
}

if (nrow(invalid_zero_bird_tetrads) > 0) {
  stop(
    "The output was written, but ", nrow(invalid_zero_bird_tetrads),
    " breeding-bird tetrads have an invalid zero-precipitation value. ",
    "Inspect invalid_zero_climate_breeding_bird_tetrads.csv before modelling."
  )
}

message("\nCoastal/island fallback completed successfully.")
message("Use this model-ready RDS for the GAM refits:")
message(complete_model_rds)
