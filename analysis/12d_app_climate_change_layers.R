# ============================================================
# 13c_preprocess_March_July_climate_change_layers.R
#
# Creates app-ready projected March-July temperature and precipitation
# change layers. This replaces the former Willow Tit special-layer script.
# ============================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tibble)
  library(terra)
})

options(scipen = 999)

project_dir <- Sys.getenv("WO_DATA_DIR", "model_data")
deployment_dir <- file.path(project_dir, "shiny app", "deployment_folder")
preprocessed_dir <- file.path(
  deployment_dir,
  "dj_data/checked_inputs/shiny_preprocessed"
)
raster_dir <- file.path(preprocessed_dir, "climate_baseline_special_rasters")
baseline_path <- file.path(
  project_dir,
  "dj_data/scenario_inputs/seven_woodland_scenarios/predictors_baseline.rds"
)

if (!file.exists(baseline_path)) {
  stop("Run the corrected March-July scenario generator first: ", baseline_path)
}
dir.create(raster_dir, recursive = TRUE, showWarnings = FALSE)

old_rasters <- list.files(raster_dir, pattern = "\\.tif$", full.names = TRUE)
if (length(old_rasters) > 0L) unlink(old_rasters)

baseline <- readRDS(baseline_path)
if (inherits(baseline, "sf")) baseline <- sf::st_drop_geometry(baseline)

required <- c(
  "tetrad_id", "easting", "northing",
  "temp_21", "precip_21", "temp_61", "precip_61"
)
missing <- setdiff(required, names(baseline))
if (length(missing) > 0L) {
  stop("Baseline data are missing: ", paste(missing, collapse = ", "))
}

baseline <- baseline |>
  mutate(
    projected_temperature_change = as.numeric(.data$temp_61) -
      as.numeric(.data$temp_21),
    projected_precipitation_change = as.numeric(.data$precip_61) -
      as.numeric(.data$precip_21)
  )

if (any(!is.finite(baseline$projected_temperature_change)) ||
    any(!is.finite(baseline$projected_precipitation_change))) {
  stop("Non-finite March-July climate changes were found.")
}

make_raster <- function(data, value_column) {
  xyz <- data |>
    transmute(
      easting = as.numeric(.data$easting),
      northing = as.numeric(.data$northing),
      value = as.numeric(.data[[value_column]])
    ) |>
    filter(is.finite(.data$easting), is.finite(.data$northing), is.finite(.data$value)) |>
    distinct(.data$easting, .data$northing, .keep_all = TRUE)
  r <- rast(xyz, type = "xyz", crs = "EPSG:27700")
  names(r) <- "value"
  project(r, "EPSG:3857", method = "bilinear")
}

specifications <- tribble(
  ~model_id, ~model_label, ~value_column, ~legend_title, ~units,
  "TEMPERATURE_CHANGE",
  "Projected change in March-July temperature",
  "projected_temperature_change",
  "March-July temperature change",
  "degrees C",
  "PRECIPITATION_CHANGE",
  "Projected change in March-July precipitation",
  "projected_precipitation_change",
  "March-July precipitation change",
  "mm"
)

lookup <- lapply(seq_len(nrow(specifications)), function(i) {
  spec <- specifications[i, ]
  values <- baseline[[spec$value_column[[1]]]]
  display_min <- as.numeric(quantile(values, 0.02, names = FALSE))
  display_max <- as.numeric(quantile(values, 0.98, names = FALSE))
  if (display_min == display_max) {
    display_min <- min(values)
    display_max <- max(values)
  }

  output_path <- file.path(raster_dir, paste0(spec$model_id[[1]], ".tif"))
  writeRaster(
    make_raster(baseline, spec$value_column[[1]]),
    output_path,
    overwrite = TRUE,
    wopt = list(gdal = c("COMPRESS=DEFLATE", "PREDICTOR=2", "ZLEVEL=6"))
  )

  tibble(
    layer_type = "climate_change",
    model_id = spec$model_id[[1]],
    model_label = spec$model_label[[1]],
    period = "change_2021_2040_to_2061_2080",
    period_label = "2021-2040 to 2061-2080",
    raster_rel_path = gsub("\\\\", "/", file.path(
      "dj_data", "checked_inputs", "shiny_preprocessed",
      "climate_baseline_special_rasters", basename(output_path)
    )),
    mean_value = mean(values),
    n_tetrads = length(values),
    display_min = display_min,
    display_max = display_max,
    legend_title = spec$legend_title[[1]],
    units = spec$units[[1]],
    abundance_q99 = NA_real_
  )
}) |>
  bind_rows()

saveRDS(
  lookup,
  file.path(preprocessed_dir, "climate_baseline_special_lookup.rds"),
  compress = "xz"
)
write_csv(
  lookup,
  file.path(preprocessed_dir, "climate_baseline_special_lookup.csv")
)

write_csv(
  baseline |>
    summarise(
      n_tetrads = n(),
      mean_temperature_change = mean(.data$projected_temperature_change),
      minimum_temperature_change = min(.data$projected_temperature_change),
      maximum_temperature_change = max(.data$projected_temperature_change),
      mean_precipitation_change = mean(.data$projected_precipitation_change),
      minimum_precipitation_change = min(.data$projected_precipitation_change),
      maximum_precipitation_change = max(.data$projected_precipitation_change),
      tetrads_with_declining_precipitation = sum(
        .data$projected_precipitation_change < 0
      )
    ),
  file.path(preprocessed_dir, "March_July_climate_change_summary.csv")
)

message("March-July climate-change layers written to: ", preprocessed_dir)

