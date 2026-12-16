# ============================================================
# 01b_download_climate_2061_2080.R
#
# Download only the two missing WorldClim CMIP6 layers:
#   - monthly maximum temperature, 2061-2080
#   - monthly precipitation, 2061-2080
#
# Model: EC-Earth3-Veg
# Pathway: SSP2-4.5
# Resolution: 30 arc-seconds
#
# The global GeoTIFFs are read using HTTP byte-range requests. Only the
# Great Britain crop is written locally. Each output must contain 12 bands.
# ============================================================

suppressPackageStartupMessages({
  library(sf)
  library(terra)
})

options(timeout = max(3600, getOption("timeout")))

project_dir <- Sys.getenv("WO_DATA_DIR", "model_data")

output_dir <- file.path(
  project_dir,
  "dj_data",
  "raw_climate",
  "WorldClim_CMIP6_EC-Earth3-Veg_ssp245_30s_GB_crops"
)

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

base_url <- paste0(
  "https://geodata.ucdavis.edu/cmip6/30s/",
  "EC-Earth3-Veg/ssp245/"
)

filenames <- c(
  "wc2.1_30s_tmax_EC-Earth3-Veg_ssp245_2061-2080.tif",
  "wc2.1_30s_prec_EC-Earth3-Veg_ssp245_2061-2080.tif"
)

# This bounding box is slightly wider than Great Britain so coastal tetrads
# are retained. Later processing can apply the exact tetrad mask.
gb_projwin <- c("-9.5", "61.5", "3.0", "49.0")

# Configure GDAL to request only the required sections of each remote TIFF.
Sys.setenv(
  GDAL_DISABLE_READDIR_ON_OPEN = "EMPTY_DIR",
  CPL_VSIL_CURL_ALLOWED_EXTENSIONS = ".tif",
  CPL_VSIL_CURL_USE_HEAD = "YES"
)

download_gb_crop <- function(filename) {
  url <- paste0(base_url, filename)
  destination <- file.path(output_dir, paste0("GB_", filename))

  # Safely resume: retain an existing valid 12-band file.
  if (file.exists(destination) && file.info(destination)$size > 0) {
    existing <- try(terra::rast(destination), silent = TRUE)

    if (!inherits(existing, "try-error") && terra::nlyr(existing) == 12) {
      message("Already available and valid: ", destination)
      return(destination)
    }

    stop(
      "An incomplete or invalid file already exists. Delete it and rerun: ",
      destination
    )
  }

  message("Extracting Great Britain section: ", filename)
  message("Destination: ", destination)

  sf::gdal_utils(
    util = "translate",
    source = paste0("/vsicurl/", url),
    destination = destination,
    options = c(
      "-of", "GTiff",
      "-projwin", gb_projwin,
      "-co", "TILED=YES",
      "-co", "COMPRESS=DEFLATE",
      "-co", "PREDICTOR=2",
      "-co", "ZLEVEL=6"
    ),
    quiet = FALSE
  )

  if (!file.exists(destination) || file.info(destination)$size == 0) {
    stop("No non-empty output was created for: ", filename)
  }

  completed <- terra::rast(destination)

  if (terra::nlyr(completed) != 12) {
    stop(
      "Downloaded crop has ", terra::nlyr(completed),
      " bands; expected 12: ", destination
    )
  }

  message(
    "Completed: ", destination,
    " (", round(file.info(destination)$size / 1024^2, 1), " MB)"
  )

  destination
}

completed_files <- vapply(
  filenames,
  download_gb_crop,
  FUN.VALUE = character(1)
)

message("Both missing climate layers are now available:")
message(paste(" -", completed_files, collapse = "\n"))

