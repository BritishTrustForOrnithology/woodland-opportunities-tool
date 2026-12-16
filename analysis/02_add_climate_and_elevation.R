# ============================================================
# 02_add_climate_and_elevation.R
#
# Build corrected model predictors for every project tetrad using:
#   - March-July mean temperature, 2021-2040
#   - March-July total precipitation, 2021-2040
#   - March-July mean temperature, 2061-2080
#   - March-July total precipitation, 2061-2080
#
# Climate values are averaged across complete 2 x 2 km tetrad polygons.
# Missing raster values are never converted to zero.
#
# Rows whose original temperature, precipitation and elevation were all zero
# are treated as failed environmental extractions. Elevation is re-extracted
# from the geodata 30-second SRTM-derived elevation layer for those rows only. Existing valid
# elevation values are left unchanged.
#
# The original dataset is not overwritten. Original annual climate columns
# and elevation are retained under explicit backup names in the new output.
# ============================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(sf)
  library(terra)
  library(tibble)
  library(ggplot2)
})

options(scipen = 999, timeout = max(3600, getOption("timeout")))

project_dir <- Sys.getenv("WO_DATA_DIR", "model_data")

env_input_options <- c(
  file.path(project_dir, "dj_data/checked_inputs/2km_res_combined_data.rds"),
  file.path(project_dir, "data/final/combined/2km_res_combined_data.rds")
)

bird_input_path <- file.path(
  project_dir,
  "data/raw/bird/Woodland_bird_atlas_data.rds"
)

climate_dir <- file.path(
  project_dir,
  "dj_data",
  "raw_climate",
  "WorldClim_CMIP6_EC-Earth3-Veg_ssp245_30s_GB_crops"
)

elevation_download_dir <- file.path(
  project_dir,
  "dj_data",
  "raw_climate",
  "elevation_30s_GBR"
)

output_dir <- file.path(
  project_dir,
  "dj_data",
  "checked_inputs",
  "March_July_climate_ssp245"
)

dir.create(elevation_download_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

available_env_paths <- env_input_options[file.exists(env_input_options)]

if (length(available_env_paths) == 0) {
  stop(
    "Neither environmental predictor input could be found:\n",
    paste(env_input_options, collapse = "\n")
  )
}

env_input_path <- available_env_paths[[1]]

climate_files <- tibble::tribble(
  ~period, ~variable, ~filename,
  "2021-2040", "tmin", "GB_wc2.1_30s_tmin_EC-Earth3-Veg_ssp245_2021-2040.tif",
  "2021-2040", "tmax", "GB_wc2.1_30s_tmax_EC-Earth3-Veg_ssp245_2021-2040.tif",
  "2021-2040", "prec", "GB_wc2.1_30s_prec_EC-Earth3-Veg_ssp245_2021-2040.tif",
  "2061-2080", "tmin", "GB_wc2.1_30s_tmin_EC-Earth3-Veg_ssp245_2061-2080.tif",
  "2061-2080", "tmax", "GB_wc2.1_30s_tmax_EC-Earth3-Veg_ssp245_2061-2080.tif",
  "2061-2080", "prec", "GB_wc2.1_30s_prec_EC-Earth3-Veg_ssp245_2061-2080.tif"
) |>
  mutate(path = file.path(climate_dir, filename))

missing_climate_files <- climate_files$path[!file.exists(climate_files$path)]

if (length(missing_climate_files) > 0) {
  stop(
    "The following required climate crops are missing:\n",
    paste(missing_climate_files, collapse = "\n")
  )
}

message("Environmental input: ", env_input_path)
message("Climate folder: ", climate_dir)

environment_data <- readRDS(env_input_path)

if (inherits(environment_data, "sf")) {
  environment_data <- sf::st_drop_geometry(environment_data)
}

required_environment_columns <- c(
  "tetrad_id", "easting", "northing",
  "temp_21", "precip_21", "elevation"
)

missing_environment_columns <- setdiff(
  required_environment_columns,
  names(environment_data)
)

if (length(missing_environment_columns) > 0) {
  stop(
    "Environmental input is missing required columns: ",
    paste(missing_environment_columns, collapse = ", ")
  )
}

environment_data <- environment_data |>
  mutate(
    tetrad_id = trimws(as.character(tetrad_id)),
    easting = as.numeric(easting),
    northing = as.numeric(northing),
    temp_21 = as.numeric(temp_21),
    precip_21 = as.numeric(precip_21),
    elevation = as.numeric(elevation),
    invalid_original_environment =
      is.finite(temp_21) & temp_21 == 0 &
      is.finite(precip_21) & precip_21 == 0 &
      is.finite(elevation) & elevation == 0,
    temp_21_original_annual = temp_21,
    precip_21_original_annual = precip_21,
    elevation_original = elevation
  )

if ("temp_61" %in% names(environment_data)) {
  environment_data$temp_61_original_annual <- as.numeric(environment_data$temp_61)
}

if ("precip_61" %in% names(environment_data)) {
  environment_data$precip_61_original_annual <- as.numeric(environment_data$precip_61)
}

tetrad_centres <- environment_data |>
  transmute(
    tetrad_id,
    easting,
    northing
  ) |>
  filter(
    !is.na(tetrad_id), tetrad_id != "",
    is.finite(easting), is.finite(northing)
  ) |>
  distinct(tetrad_id, .keep_all = TRUE)

if (nrow(tetrad_centres) != n_distinct(environment_data$tetrad_id)) {
  stop(
    "Some environmental tetrads have missing coordinates or duplicate IDs. ",
    "Resolve these before climate extraction."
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

message("Constructing complete 2 x 2 km tetrad polygons...")

tetrad_sf <- sf::st_sf(
  tetrad_centres,
  geometry = sf::st_sfc(
    Map(
      make_tetrad_square,
      tetrad_centres$easting,
      tetrad_centres$northing
    ),
    crs = 27700
  )
)

read_monthly_climate <- function(path, variable) {
  raster <- terra::rast(path)

  if (terra::nlyr(raster) != 12) {
    stop(
      basename(path), " contains ", terra::nlyr(raster),
      " layers; expected 12 monthly layers."
    )
  }

  # Detect WorldClim temperature stored as degrees C multiplied by ten.
  if (variable %in% c("tmin", "tmax")) {
    sampled <- terra::spatSample(
      raster,
      size = 10000,
      method = "regular",
      na.rm = TRUE,
      values = TRUE,
      as.df = TRUE
    )

    typical_absolute_value <- stats::median(
      abs(as.numeric(as.matrix(sampled))),
      na.rm = TRUE
    )

    if (is.finite(typical_absolute_value) && typical_absolute_value > 40) {
      raster <- raster / 10
    }
  }

  raster
}

complete_layer_mean <- function(raster, expected_layers) {
  finite_layer_count <- terra::sum(!is.na(raster))
  result <- terra::mean(raster, na.rm = TRUE)
  result[finite_layer_count < expected_layers] <- NA
  result
}

complete_layer_sum <- function(raster, expected_layers) {
  finite_layer_count <- terra::sum(!is.na(raster))
  result <- terra::sum(raster, na.rm = TRUE)
  result[finite_layer_count < expected_layers] <- NA
  result
}

make_breeding_rasters <- function(period) {
  period_files <- climate_files |>
    filter(.data$period == .env$period)

  path_for <- function(variable) {
    path <- period_files$path[period_files$variable == variable]
    if (length(path) != 1) stop("Cannot resolve ", variable, " for ", period)
    path
  }

  tmin <- read_monthly_climate(path_for("tmin"), "tmin")
  tmax <- read_monthly_climate(path_for("tmax"), "tmax")
  precipitation <- read_monthly_climate(path_for("prec"), "prec")

  if (!terra::compareGeom(tmin, tmax, precipitation, stopOnError = FALSE)) {
    stop("Monthly climate rasters are not aligned for ", period)
  }

  breeding_months <- 3:7
  monthly_mean_temperature <- (tmin + tmax) / 2

  list(
    temperature = complete_layer_mean(
      monthly_mean_temperature[[breeding_months]],
      length(breeding_months)
    ),
    precipitation = complete_layer_sum(
      precipitation[[breeding_months]],
      length(breeding_months)
    )
  )
}

message("Calculating March-July climate rasters...")

climate_21 <- make_breeding_rasters("2021-2040")
climate_61 <- make_breeding_rasters("2061-2080")

names(climate_21$temperature) <- "temp_breed_21"
names(climate_21$precipitation) <- "precip_breed_21"
names(climate_61$temperature) <- "temp_breed_61"
names(climate_61$precipitation) <- "precip_breed_61"

breeding_climate_rasters <- c(
  climate_21$temperature,
  climate_21$precipitation,
  climate_61$temperature,
  climate_61$precipitation
)

breeding_raster_path <- file.path(
  output_dir,
  "WorldClim_EC-Earth3-Veg_ssp245_March_July_2021_2040_2061_2080.tif"
)

terra::writeRaster(
  breeding_climate_rasters,
  breeding_raster_path,
  overwrite = TRUE,
  wopt = list(gdal = c("COMPRESS=DEFLATE", "PREDICTOR=2", "ZLEVEL=6"))
)

message("Extracting March-July climate across tetrad polygons...")

tetrad_climate_sf <- sf::st_transform(
  tetrad_sf,
  terra::crs(breeding_climate_rasters)
)

climate_extracted <- terra::extract(
  breeding_climate_rasters,
  terra::vect(tetrad_climate_sf),
  fun = mean,
  na.rm = TRUE,
  exact = TRUE
)

if (nrow(climate_extracted) != nrow(tetrad_centres)) {
  stop("Climate extraction did not return exactly one row per tetrad.")
}

climate_by_tetrad <- bind_cols(
  tetrad_centres,
  as_tibble(climate_extracted) |>
    select(-ID)
) |>
  mutate(
    across(
      c(temp_breed_21, precip_breed_21, temp_breed_61, precip_breed_61),
      ~ if_else(is.finite(.x), as.numeric(.x), NA_real_)
    ),
    temp_breed_change = temp_breed_61 - temp_breed_21,
    precip_breed_change = precip_breed_61 - precip_breed_21
  )

# Download a country crop of 30-second SRTM-derived elevation only when it is
# not already cached. This is used solely to repair original triple-zero rows.
if (!requireNamespace("geodata", quietly = TRUE)) {
  stop(
    "Package 'geodata' is required for the elevation repair. Install it with:\n",
    "install.packages('geodata')"
  )
}

message("Loading the 30-second SRTM-derived Great Britain elevation surface...")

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

names(elevation_raster) <- "elevation_repair_30s"

message("Extracting elevation across tetrad polygons...")

tetrad_elevation_sf <- sf::st_transform(
  tetrad_sf,
  terra::crs(elevation_raster)
)

elevation_extracted <- terra::extract(
  elevation_raster,
  terra::vect(tetrad_elevation_sf),
  fun = mean,
  na.rm = TRUE,
  exact = TRUE
)

if (nrow(elevation_extracted) != nrow(tetrad_centres)) {
  stop("Elevation extraction did not return exactly one row per tetrad.")
}

elevation_by_tetrad <- bind_cols(
  tetrad_centres |>
    select(tetrad_id),
  as_tibble(elevation_extracted) |>
    select(-ID)
) |>
  mutate(
    elevation_repair_30s = if_else(
      is.finite(elevation_repair_30s),
      as.numeric(elevation_repair_30s),
      NA_real_
    )
  )

corrected_model_data <- environment_data |>
  select(
    -any_of(c(
      "temp_breed_21", "precip_breed_21",
      "temp_breed_61", "precip_breed_61",
      "temp_breed_change", "precip_breed_change",
      "elevation_repair_30s"
    ))
  ) |>
  left_join(
    climate_by_tetrad |>
      select(-easting, -northing),
    by = "tetrad_id"
  ) |>
  left_join(elevation_by_tetrad, by = "tetrad_id") |>
  mutate(
    elevation = if_else(
      invalid_original_environment & is.finite(elevation_repair_30s),
      elevation_repair_30s,
      elevation_original
    ),
    # These are the model-facing names used by the existing GAM scripts.
    temp_21 = temp_breed_21,
    precip_21 = precip_breed_21,
    temp_61 = temp_breed_61,
    precip_61 = precip_breed_61
  )

# ------------------------------------------------------------
# Climate-analogue counts
# ------------------------------------------------------------
# A future tetrad's analogue count is the number of tetrads under the
# 2021-2040 climate that fall in the same small climate bin.
temperature_bin_width <- 0.25  # degrees C
precipitation_bin_width <- 25  # mm over March-July

bin_climate <- function(value, width) {
  if_else(
    is.finite(value),
    floor(value / width) * width,
    NA_real_
  )
}

current_climate_bins <- corrected_model_data |>
  transmute(
    temp_bin = bin_climate(temp_breed_21, temperature_bin_width),
    precip_bin = bin_climate(
      precip_breed_21,
      precipitation_bin_width
    )
  )

future_climate_bins <- corrected_model_data |>
  transmute(
    tetrad_id,
    easting,
    northing,
    temp_breed_61,
    precip_breed_61,
    temp_bin = bin_climate(temp_breed_61, temperature_bin_width),
    precip_bin = bin_climate(
      precip_breed_61,
      precipitation_bin_width
    )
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

corrected_model_data <- corrected_model_data |>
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
  candidates <- c(0, 1, 5, 10, 25, 50, 100, 250, 500, 1000, 2500, 5000, 10000)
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
        "Bins: ", temperature_bin_width, "°C and/or ",
        precipitation_bin_width, " mm. Red indicates few or no present-day analogues."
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

  invisible(map)
}

message("Creating climate-analogue tetrad maps...")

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

# Identify the breeding-season bird tetrads so that failures affecting model
# fitting cause the script to stop rather than being silently overlooked.
if (!file.exists(bird_input_path)) {
  stop("Cannot find the bird input needed for validation: ", bird_input_path)
}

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

model_validation <- corrected_model_data |>
  semi_join(breeding_bird_ids, by = "tetrad_id") |>
  transmute(
    tetrad_id,
    easting,
    northing,
    invalid_original_environment,
    temp_21,
    precip_21,
    temp_61,
    precip_61,
    elevation,
    elevation_original,
    elevation_repair_30s,
    complete_corrected_environment = if_all(
      c(temp_21, precip_21, temp_61, precip_61, elevation),
      is.finite
    )
  )

unresolved_bird_tetrads <- model_validation |>
  filter(!complete_corrected_environment)

originally_invalid_validation <- model_validation |>
  filter(invalid_original_environment)

zero_climate_tetrads <- corrected_model_data |>
  transmute(
    tetrad_id,
    easting,
    northing,
    temp_21,
    precip_21,
    temp_61,
    precip_61,
    zero_temp_21 = is.finite(temp_21) & temp_21 == 0,
    zero_precip_21 = is.finite(precip_21) & precip_21 == 0,
    zero_temp_61 = is.finite(temp_61) & temp_61 == 0,
    zero_precip_61 = is.finite(precip_61) & precip_61 == 0,
    impossible_zero_pair_21 = zero_temp_21 & zero_precip_21,
    impossible_zero_pair_61 = zero_temp_61 & zero_precip_61
  ) |>
  filter(
    zero_temp_21 | zero_precip_21 |
      zero_temp_61 | zero_precip_61
  ) |>
  mutate(
    has_breeding_bird_data = tetrad_id %in% breeding_bird_ids$tetrad_id
  )

invalid_zero_bird_tetrads <- zero_climate_tetrads |>
  filter(
    has_breeding_bird_data,
    zero_precip_21 | zero_precip_61 |
      impossible_zero_pair_21 | impossible_zero_pair_61
  )

quality_summary <- tibble(
  measure = c(
    "Environmental input tetrads",
    "Breeding bird tetrads matched to environmental data",
    "Original triple-zero environmental tetrads",
    "Original triple-zero tetrads with breeding bird data",
    "Original triple-zero bird tetrads with complete corrected values",
    "Breeding bird tetrads still missing any corrected model variable",
    "Current-period tetrads with March-July temperature equal to zero",
    "Current-period tetrads with March-July precipitation equal to zero",
    "Current-period tetrads with temperature and precipitation both zero",
    "Future-period tetrads with March-July temperature equal to zero",
    "Future-period tetrads with March-July precipitation equal to zero",
    "Future-period tetrads with temperature and precipitation both zero",
    "Breeding bird tetrads with an invalid zero-precipitation value",
    "Future tetrads with no current temperature analogue",
    "Future tetrads with no current precipitation analogue",
    "Future tetrads with no current joint climate analogue",
    "Median March-July temperature change",
    "Median March-July precipitation change",
    "Tetrads with declining March-July precipitation"
  ),
  value = c(
    nrow(corrected_model_data),
    nrow(model_validation),
    sum(corrected_model_data$invalid_original_environment, na.rm = TRUE),
    nrow(originally_invalid_validation),
    sum(
      originally_invalid_validation$complete_corrected_environment,
      na.rm = TRUE
    ),
    nrow(unresolved_bird_tetrads),
    sum(corrected_model_data$temp_21 == 0, na.rm = TRUE),
    sum(corrected_model_data$precip_21 == 0, na.rm = TRUE),
    sum(
      corrected_model_data$temp_21 == 0 &
        corrected_model_data$precip_21 == 0,
      na.rm = TRUE
    ),
    sum(corrected_model_data$temp_61 == 0, na.rm = TRUE),
    sum(corrected_model_data$precip_61 == 0, na.rm = TRUE),
    sum(
      corrected_model_data$temp_61 == 0 &
        corrected_model_data$precip_61 == 0,
      na.rm = TRUE
    ),
    nrow(invalid_zero_bird_tetrads),
    sum(
      climate_analogue_by_tetrad$current_temperature_analogue_tetrads == 0,
      na.rm = TRUE
    ),
    sum(
      climate_analogue_by_tetrad$current_precipitation_analogue_tetrads == 0,
      na.rm = TRUE
    ),
    sum(
      climate_analogue_by_tetrad$current_joint_climate_analogue_tetrads == 0,
      na.rm = TRUE
    ),
    stats::median(corrected_model_data$temp_breed_change, na.rm = TRUE),
    stats::median(corrected_model_data$precip_breed_change, na.rm = TRUE),
    sum(corrected_model_data$precip_breed_change < 0, na.rm = TRUE)
  )
)

output_rds <- file.path(
  output_dir,
  "2km_res_combined_data_March_July_climate_corrected.rds"
)

output_csv <- file.path(
  output_dir,
  "March_July_climate_by_tetrad.csv"
)

saveRDS(corrected_model_data, output_rds, compress = FALSE)

write_csv(
  corrected_model_data |>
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
      current_temperature_analogue_tetrads,
      current_precipitation_analogue_tetrads,
      current_joint_climate_analogue_tetrads
    ),
  output_csv
)

write_csv(
  quality_summary,
  file.path(output_dir, "March_July_climate_quality_summary.csv")
)

write_csv(
  unresolved_bird_tetrads,
  file.path(output_dir, "unresolved_breeding_bird_tetrads.csv")
)

write_csv(
  originally_invalid_validation,
  file.path(output_dir, "original_triple_zero_bird_tetrads_after_repair.csv")
)

write_csv(
  zero_climate_tetrads,
  file.path(output_dir, "March_July_zero_climate_value_check.csv")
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
  "Climate source: WorldClim CMIP6 30 arc-second monthly data",
  "Global climate model: EC-Earth3-Veg",
  "Pathway: SSP2-4.5",
  "Periods: 2021-2040 and 2061-2080",
  "Breeding season: March-July inclusive",
  "Temperature: mean of monthly (tmin + tmax) / 2 across March-July",
  "Precipitation: sum of monthly precipitation across March-July",
  "Tetrad aggregation: mean across valid raster cells intersecting each complete 2 x 2 km polygon",
  "Missing raster cells are retained as missing and are never converted to zero",
  paste0("Temperature analogue bin width: ", temperature_bin_width, " degrees C"),
  paste0("Precipitation analogue bin width: ", precipitation_bin_width, " mm"),
  "Joint analogue count: number of 2021-2040 tetrads in the same temperature and precipitation bins as each 2061-2080 tetrad",
  "Elevation repair: geodata 30-second SRTM-derived elevation, applied only to original triple-zero rows",
  paste0("Environmental input: ", env_input_path),
  paste0("Corrected output: ", output_rds)
)

writeLines(
  metadata,
  file.path(output_dir, "March_July_climate_metadata.txt")
)

message("\nQuality summary")
print(as.data.frame(quality_summary), row.names = FALSE)

if (nrow(unresolved_bird_tetrads) > 0) {
  stop(
    "The output files were written, but ", nrow(unresolved_bird_tetrads),
    " breeding bird tetrads still lack at least one corrected environmental ",
    "value. Inspect unresolved_breeding_bird_tetrads.csv before refitting models."
  )
}

if (nrow(invalid_zero_bird_tetrads) > 0) {
  stop(
    "The output files were written, but ", nrow(invalid_zero_bird_tetrads),
    " breeding bird tetrads still have zero March-July precipitation. ",
    "Inspect March_July_zero_climate_value_check.csv before refitting models."
  )
}

message("\nCorrection completed successfully.")
message("Model-ready RDS: ", output_rds)
