# ============================================================
# 12f_app_wader_maps.R
#
# Converts Wader_Zonal_Map.csv from 1 km squares to two 2 km
# tetrad-scale comparison layers for the Woodland Opportunities app:
#   1. Curlew index
#   2. All-wader index (ten species weighted equally)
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
  all_wader_index_1km = rowMeans(rescaled_scores)
)

wader_tetrad_scores <- wader_1km_processed |>
  group_by(tetrad_id, tetrad_easting, tetrad_northing) |>
  summarise(
    n_1km_squares = n(),
    curlew_index = mean(curlew_index_1km),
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
wader_raster_path <- file.path(output_dir, "all_wader_index_2km_3857.tif")

make_tetrad_raster(wader_tetrad_scores$curlew_index, curlew_raster_path)
make_tetrad_raster(wader_tetrad_scores$all_wader_index, wader_raster_path)

readr::write_csv(
  wader_tetrad_scores,
  file.path(output_dir, "wader_comparison_tetrad_scores.csv")
)

wader_comparison_lookup <- tibble(
  layer_id = c("curlew_index", "all_wader_index"),
  layer_label = c("Curlew index", "All-wader index"),
  legend_title = c("Curlew index", "All-wader index"),
  minimum = 0,
  maximum = 100,
  raster_rel_path = file.path(
    "dj_data",
    "checked_inputs",
    "shiny_preprocessed",
    "wader_comparison",
    c("curlew_index_2km_3857.tif", "all_wader_index_2km_3857.tif")
  ),
  source_file = basename(input_path),
  aggregation = c(
    "Mean rescaled Curlew score across available 1 km squares",
    "Equal-weight mean rescaled score across ten species and available 1 km squares"
  )
)

saveRDS(
  wader_comparison_lookup,
  file.path(preprocessed_dir, "wader_comparison_lookup.rds"),
  compress = FALSE
)

message("Wader comparison preprocessing complete.")
message("Tetrads: ", format(nrow(wader_tetrad_scores), big.mark = ","))
message("Outputs: ", output_dir)
