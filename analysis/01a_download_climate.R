# ============================================================
# 01a_download_climate.R
#
# Download and prepare April-July climate predictors from WorldClim CMIP6.
#
# Model:   EC-Earth3-Veg
# Pathway: SSP2-4.5
# Periods: 2021-2040 and 2061-2080
# Output variables:
#   temp_aj_21   mean April-July temperature (degrees C)
#   precip_aj_21 total April-July precipitation (mm)
#   temp_aj_61   mean April-July temperature (degrees C)
#   precip_aj_61 total April-July precipitation (mm)
#
# Values are averaged across each complete 2 x 2 km tetrad polygon.
# Global rasters are read remotely using HTTP byte-range requests; only a
# Great Britain crop is written locally.
# Existing annual climate variables and source files are not overwritten.
# ============================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(sf)
  library(terra)
  library(tibble)
})

options(scipen = 999, timeout = max(3600, getOption("timeout")))

project_dir <- Sys.getenv("WO_DATA_DIR", "model_data")

baseline_predictor_path <- file.path(
  project_dir,
  "dj_data",
  "scenario_inputs",
  "seven_woodland_scenarios",
  "predictors_baseline.rds"
)

uk_crop_dir <- file.path(
  project_dir,
  "dj_data",
  "raw_climate",
  "WorldClim_CMIP6_EC-Earth3-Veg_ssp245_30s_GB_crops"
)

output_dir <- file.path(
  project_dir,
  "dj_data",
  "checked_inputs",
  "april_july_climate_ssp245"
)

dir.create(uk_crop_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

if (!file.exists(baseline_predictor_path)) {
  stop("Cannot find tetrad predictor data: ", baseline_predictor_path)
}

base_url <- paste0(
  "https://geodata.ucdavis.edu/cmip6/30s/",
  "EC-Earth3-Veg/ssp245/"
)

downloads <- tribble(
  ~period, ~variable, ~filename,
  "2021-2040", "tmin", "wc2.1_30s_tmin_EC-Earth3-Veg_ssp245_2021-2040.tif",
  "2021-2040", "tmax", "wc2.1_30s_tmax_EC-Earth3-Veg_ssp245_2021-2040.tif",
  "2021-2040", "prec", "wc2.1_30s_prec_EC-Earth3-Veg_ssp245_2021-2040.tif",
  "2061-2080", "tmin", "wc2.1_30s_tmin_EC-Earth3-Veg_ssp245_2061-2080.tif",
  "2061-2080", "tmax", "wc2.1_30s_tmax_EC-Earth3-Veg_ssp245_2061-2080.tif",
  "2061-2080", "prec", "wc2.1_30s_prec_EC-Earth3-Veg_ssp245_2061-2080.tif"
) |>
  mutate(
    url = paste0(base_url, filename),
    local_path = file.path(uk_crop_dir, paste0("GB_", filename))
  )

# April, May, June and July.
breeding_months <- 4:7

# The crop is deliberately a little wider than Great Britain. Tetrad polygons
# provide the final spatial mask.
gb_extent_4326 <- terra::ext(-9.5, 3.0, 49.0, 61.5)

# Ask GDAL to use HTTP byte-range requests. This reads only the portions of
# each global GeoTIFF needed for the Great Britain crop. It does not download
# the complete global files.
Sys.setenv(
  GDAL_DISABLE_READDIR_ON_OPEN = "EMPTY_DIR",
  CPL_VSIL_CURL_ALLOWED_EXTENSIONS = ".tif",
  CPL_VSIL_CURL_USE_HEAD = "YES"
)

create_uk_crop <- function(url, destination) {
  if (file.exists(destination) && file.info(destination)$size > 0) {
    existing <- try(terra::rast(destination), silent = TRUE)
    if (!inherits(existing, "try-error") && terra::nlyr(existing) == 12) {
      message("Already available: ", basename(destination))
      return(invisible(destination))
    }
  }

  remote_path <- paste0("/vsicurl/", url)
  message("Extracting Great Britain section: ", basename(url))
  message("Destination: ", destination)

  tryCatch({
    # gdal_translate sends a single spatial-window request and writes directly
    # to destination. Unlike terra::crop() on a remote source, it does not
    # first construct the full cropped raster in memory.
    sf::gdal_utils(
      util = "translate",
      source = remote_path,
      destination = destination,
      options = c(
        "-of", "GTiff",
        "-projwin", "-9.5", "61.5", "3.0", "49.0",
        "-co", "TILED=YES",
        "-co", "COMPRESS=DEFLATE",
        "-co", "PREDICTOR=2",
        "-co", "ZLEVEL=6"
      ),
      quiet = FALSE
    )

    if (!file.exists(destination) || file.info(destination)$size == 0) {
      stop("GDAL finished without creating a non-empty crop file.")
    }

    completed <- terra::rast(destination)
    if (terra::nlyr(completed) != 12) {
      stop(
        "Completed crop contains ", terra::nlyr(completed),
        " layers; expected 12 monthly layers."
      )
    }

    message(
      "Completed: ", basename(destination), " (",
      round(file.info(destination)$size / 1024^2, 1), " MB)"
    )
  }, error = function(error) {
    if (file.exists(destination)) unlink(destination)
    stop(
      "UK-only remote reading failed for:\n", url,
      "\n\n", conditionMessage(error),
      "\n\nNo global file was intentionally downloaded. ",
      "This usually means that the installed GDAL version or the remote ",
      "server does not support HTTP range reading for this file.",
      call. = FALSE
    )
  })

  invisible(destination)
}

for (i in seq_len(nrow(downloads))) {
  create_uk_crop(downloads$url[[i]], downloads$local_path[[i]])
}

failed_crops <- downloads$local_path[
  !file.exists(downloads$local_path) |
    file.info(downloads$local_path)$size == 0
]

if (length(failed_crops) > 0) {
  stop("Great Britain climate crops are missing:\n", paste(failed_crops, collapse = "\n"))
}

read_monthly_crop <- function(path, variable) {
  raster <- terra::rast(path)
  if (terra::nlyr(raster) != 12) {
    stop(path, " contains ", terra::nlyr(raster), " layers; expected 12 months.")
  }
  raster <- terra::crop(raster, gb_extent_4326)
  raster <- raster[[breeding_months]]

  # WorldClim temperature GeoTIFFs are commonly stored as degrees C x 10.
  # Detect that representation from the cropped values and convert if needed.
  if (variable %in% c("tmin", "tmax")) {
    sample_values <- terra::spatSample(
      raster, size = 10000, method = "regular", na.rm = TRUE,
      values = TRUE, as.df = TRUE
    )
    typical_absolute_value <- median(
      abs(as.numeric(as.matrix(sample_values))),
      na.rm = TRUE
    )
    if (is.finite(typical_absolute_value) && typical_absolute_value > 40) {
      raster <- raster / 10
    }
  }

  raster
}

make_period_rasters <- function(period) {
  period_files <- downloads |> filter(.data$period == .env$period)
  path_for <- function(variable) {
    path <- period_files$local_path[period_files$variable == variable]
    if (length(path) != 1) stop("Cannot resolve ", variable, " for ", period)
    path
  }

  tmin <- read_monthly_crop(path_for("tmin"), "tmin")
  tmax <- read_monthly_crop(path_for("tmax"), "tmax")
  precipitation <- read_monthly_crop(path_for("prec"), "prec")

  if (!terra::compareGeom(tmin, tmax, precipitation, stopOnError = FALSE)) {
    stop("Monthly climate rasters are not geometrically aligned for ", period)
  }

  monthly_mean_temperature <- (tmin + tmax) / 2

  list(
    temperature = terra::mean(monthly_mean_temperature, na.rm = TRUE),
    precipitation = terra::sum(precipitation, na.rm = TRUE)
  )
}

climate_21 <- make_period_rasters("2021-2040")
climate_61 <- make_period_rasters("2061-2080")

names(climate_21$temperature) <- "temp_aj_21"
names(climate_21$precipitation) <- "precip_aj_21"
names(climate_61$temperature) <- "temp_aj_61"
names(climate_61$precipitation) <- "precip_aj_61"

seasonal_rasters <- c(
  climate_21$temperature,
  climate_21$precipitation,
  climate_61$temperature,
  climate_61$precipitation
)

seasonal_raster_path <- file.path(
  output_dir,
  "WorldClim_EC-Earth3-Veg_ssp245_April_July_2021_2040_2061_2080.tif"
)

terra::writeRaster(
  seasonal_rasters,
  seasonal_raster_path,
  overwrite = TRUE,
  wopt = list(gdal = c("COMPRESS=DEFLATE", "PREDICTOR=2", "ZLEVEL=6"))
)

predictors <- readRDS(baseline_predictor_path)
required_tetrad_columns <- c("tetrad_id", "easting", "northing")
missing_tetrad_columns <- setdiff(required_tetrad_columns, names(predictors))
if (length(missing_tetrad_columns) > 0) {
  stop(
    "Predictor data are missing tetrad columns: ",
    paste(missing_tetrad_columns, collapse = ", ")
  )
}

tetrad_centres <- predictors |>
  transmute(
    tetrad_id = as.character(tetrad_id),
    easting = as.numeric(easting),
    northing = as.numeric(northing)
  ) |>
  filter(is.finite(easting), is.finite(northing)) |>
  distinct(tetrad_id, .keep_all = TRUE)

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

message("Constructing 2 x 2 km tetrad polygons...")
tetrad_geometry <- sf::st_sfc(
  Map(make_tetrad_square, tetrad_centres$easting, tetrad_centres$northing),
  crs = 27700
)
tetrad_sf <- sf::st_sf(tetrad_centres, geometry = tetrad_geometry)
tetrad_sf_4326 <- sf::st_transform(tetrad_sf, 4326)

message("Averaging April-July climate across tetrads; this may take a while...")
extracted <- terra::extract(
  seasonal_rasters,
  terra::vect(tetrad_sf_4326),
  fun = mean,
  na.rm = TRUE,
  exact = TRUE
)

if (nrow(extracted) != nrow(tetrad_centres)) {
  stop("Climate extraction did not return exactly one row per tetrad.")
}

climate_by_tetrad <- bind_cols(
  tetrad_centres,
  as_tibble(extracted) |> select(-ID)
) |>
  mutate(
    temp_aj_change = temp_aj_61 - temp_aj_21,
    precip_aj_change = precip_aj_61 - precip_aj_21
  )

summary_table <- climate_by_tetrad |>
  summarise(
    n_tetrads = n(),
    n_complete = sum(if_all(
      c(temp_aj_21, precip_aj_21, temp_aj_61, precip_aj_61),
      is.finite
    )),
    minimum_temperature_change = min(temp_aj_change, na.rm = TRUE),
    median_temperature_change = median(temp_aj_change, na.rm = TRUE),
    maximum_temperature_change = max(temp_aj_change, na.rm = TRUE),
    minimum_precipitation_change = min(precip_aj_change, na.rm = TRUE),
    median_precipitation_change = median(precip_aj_change, na.rm = TRUE),
    maximum_precipitation_change = max(precip_aj_change, na.rm = TRUE),
    n_drier_tetrads = sum(precip_aj_change < 0, na.rm = TRUE),
    percentage_drier_tetrads = 100 * mean(precip_aj_change < 0, na.rm = TRUE)
  )

saveRDS(
  climate_by_tetrad,
  file.path(output_dir, "April_July_climate_by_tetrad.rds")
)
write_csv(
  climate_by_tetrad,
  file.path(output_dir, "April_July_climate_by_tetrad.csv")
)
write_csv(
  summary_table,
  file.path(output_dir, "April_July_climate_change_summary.csv")
)

metadata <- c(
  "Source: WorldClim CMIP6 30 arc-second monthly data",
  "Global climate model: EC-Earth3-Veg",
  "Pathway: SSP2-4.5",
  "Periods: 2021-2040 and 2061-2080",
  "Season: April-July inclusive",
  "Download method: remote HTTP byte-range reads; local files contain Great Britain crops only",
  "Temperature: mean of monthly (tmin + tmax) / 2 across April-July",
  "Precipitation: sum of monthly total precipitation across April-July",
  "Tetrad aggregation: mean raster value across each complete 2 x 2 km tetrad",
  "WorldClim information: https://www.worldclim.org/data/cmip6/cmip6_clim30s.html"
)
writeLines(metadata, file.path(output_dir, "April_July_climate_metadata.txt"))

print(as.data.frame(summary_table), row.names = FALSE)
message("Finished. Outputs written to: ", output_dir)
