# ============================================================
# 11a_climate_novelty_raster.R
#
# Turns the tetrad-level climate analogue counts from
# 13d_create_March_July_future_climate_analogue_maps.R into an app raster.
#
# Value = log10(1 + number of 2021-2040 tetrads whose March-July temperature
# and precipitation fall in the same bin (0.25 C x 25 mm) as the tetrad's
# projected 2061-2080 climate). 0 = no current analogue (novel climate).
#
# Same projection method as the other app rasters: EPSG:27700 raster from
# tetrad centres, projected to EPSG:3857 (bilinear).
#
# Output: <deployment_folder>/data/rasters/climate/climate_novelty.tif
# ============================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(terra)
})

project_dir <- Sys.getenv("WO_DATA_DIR", "model_data")
deploy_dir <- Sys.getenv("WO_APP_DIR", getwd())
out_dir <- file.path(deploy_dir, "data/rasters/climate")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

counts <- read_csv(
  file.path(
    project_dir, "dj_outputs/model_diagnostics",
    "March_July_future_climate_analogues",
    "March_July_climate_analogue_counts_by_tetrad.csv"
  ),
  show_col_types = FALSE
)

r27700 <- terra::rast(
  counts |>
    transmute(easting, northing,
              novelty = log10(1 + current_joint_climate_analogue_tetrads)),
  type = "xyz", crs = "EPSG:27700"
)
r3857 <- terra::project(r27700, "EPSG:3857", method = "bilinear")
names(r3857) <- "climate_novelty"

terra::writeRaster(
  r3857, file.path(out_dir, "climate_novelty.tif"),
  overwrite = TRUE, datatype = "FLT4S",
  gdal = c("COMPRESS=DEFLATE", "PREDICTOR=3", "ZLEVEL=6")
)

# Class shares quoted in the app text.
n <- counts$current_joint_climate_analogue_tetrads
print(round(100 * prop.table(table(cut(
  n, c(-Inf, 0, 9, 99, 499, Inf),
  labels = c("none", "1-9", "10-99", "100-499", "500+")
))), 1))
message("Tetrads: ", nrow(counts))
