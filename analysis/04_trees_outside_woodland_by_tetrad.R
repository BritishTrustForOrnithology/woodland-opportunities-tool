# ============================================================
# 04_trees_outside_woodland_by_tetrad.R
#
# Purpose:
# Aggregate the National Trees Outside Woodland Map to 2 km tetrads
# and add the resulting variables to the Woodland Opportunities
# checked modelling inputs.
#
# Main new predictor:
#   tow_cover_pct = % of each 2 km tetrad covered by Trees Outside Woodland
#
# Outputs:
#   dj_data/checked_inputs/trees_outside_woodland_by_tetrad.rds
#   dj_data/checked_inputs/trees_outside_woodland_by_tetrad.csv
#   dj_data/checked_inputs/2km_res_all_data_with_tow.rds
#   dj_data/checked_inputs/2km_res_all_data_future_clim_with_tow.rds
#
# Notes:
#   - Assumes tetrad easting/northing are tetrad centroids in EPSG:27700.
#   - Builds 2 km square polygons around each tetrad centroid.
#   - Uses exact polygon intersection, so this may take some time.
# ============================================================

# ============================================================
# 1. Setup
# ============================================================

project_dir <- Sys.getenv("WO_DATA_DIR", "model_data")
setup_path <- file.path(project_dir, "dj_code", "00_setup_paths.R")

if (file.exists(setup_path)) {
  source(setup_path)
} else {
  checked_input_dir <- file.path(project_dir, "dj_data", "checked_inputs")
}

suppressPackageStartupMessages({
  library(sf)
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(tibble)
  library(stringr)
})

sf::sf_use_s2(FALSE)

# ---- User inputs ----
checked_input_path <- file.path(
  checked_input_dir,
  "2km_res_all_data.rds"
)

future_input_path <- file.path(
  checked_input_dir,
  "2km_res_all_data_future_clim.rds"
)

tow_gdb <- file.path(
  project_dir,
  "dj_data",
  "TOW_gdb_unzipped",
  "National_Trees_Outside_Woodland_Map.gdb"
)

# Optional: if the TOW dataset contains a class/type field, the script will try
# to aggregate by class as well as total TOW cover. If it cannot find a class
# column, it will just make total TOW cover.
tow_class_candidates <- c(
  "class", "Class", "CLASS",
  "type", "Type", "TYPE",
  "feature_type", "Feature_Type", "FEATURE_TYPE",
  "category", "Category", "CATEGORY",
  "theme", "Theme", "THEME",
  "label", "Label", "LABEL",
  "gridcode", "Gridcode", "GRIDCODE",
  "code", "Code", "CODE"
)

out_tow_rds <- file.path(
  checked_input_dir,
  "trees_outside_woodland_by_tetrad.rds"
)

out_tow_csv <- file.path(
  checked_input_dir,
  "trees_outside_woodland_by_tetrad.csv"
)

out_checked_with_tow <- file.path(
  checked_input_dir,
  "2km_res_all_data_with_tow.rds"
)

out_future_with_tow <- file.path(
  checked_input_dir,
  "2km_res_all_data_future_clim_with_tow.rds"
)

# ============================================================
# 2. Helper functions
# ============================================================

clean_names_for_vars <- function(x) {
  x |>
    as.character() |>
    stringr::str_trim() |>
    stringr::str_to_lower() |>
    stringr::str_replace_all("[^a-z0-9]+", "_") |>
    stringr::str_replace_all("^_|_$", "") |>
    stringr::str_replace_all("_+", "_")
}

make_tetrad_square <- function(x, y, half_size = 1000) {
  sf::st_polygon(list(matrix(
    c(
      x - half_size, y - half_size,
      x + half_size, y - half_size,
      x + half_size, y + half_size,
      x - half_size, y + half_size,
      x - half_size, y - half_size
    ),
    ncol = 2,
    byrow = TRUE
  )))
}

read_tow_layer <- function(gdb_path, layer_name, tetrad_sf) {
  tetrad_bbox <- sf::st_bbox(tetrad_sf)
  bbox_sfc <- sf::st_as_sfc(tetrad_bbox)
  bbox_wkt <- sf::st_as_text(bbox_sfc)

  message("\nReading TOW layer with bbox filter if supported by GDAL...")

  read_with_layer <- function(use_wkt = TRUE) {
    args <- list(
      dsn = gdb_path,
      quiet = FALSE
    )

    if (!is.null(layer_name) && !is.na(layer_name)) {
      args$layer <- layer_name
    }

    if (use_wkt) {
      args$wkt_filter <- bbox_wkt
    }

    do.call(sf::st_read, args)
  }

  out <- tryCatch(
    {
      read_with_layer(use_wkt = TRUE)
    },
    error = function(e) {
      message("BBox-filtered read failed; trying to read the full layer.")
      message("Original error: ", conditionMessage(e))
      read_with_layer(use_wkt = FALSE)
    }
  )

  out
}

# ============================================================
# 3. Load checked tetrad data and create tetrad polygons
# ============================================================

if (!file.exists(checked_input_path)) {
  stop("Cannot find checked input data: ", checked_input_path)
}

checked_tbl <- readRDS(checked_input_path)

if (inherits(checked_tbl, "sf")) {
  checked_tbl_no_geom <- sf::st_drop_geometry(checked_tbl)
} else {
  checked_tbl_no_geom <- checked_tbl
}

required_tetrad_cols <- c("tetrad_id", "easting", "northing")
missing_tetrad_cols <- setdiff(required_tetrad_cols, names(checked_tbl_no_geom))

if (length(missing_tetrad_cols) > 0) {
  stop(
    "Checked input data is missing required tetrad columns: ",
    paste(missing_tetrad_cols, collapse = ", ")
  )
}

tetrad_centres <- checked_tbl_no_geom |>
  distinct(tetrad_id, easting, northing) |>
  filter(
    !is.na(tetrad_id),
    !is.na(easting),
    !is.na(northing)
  )

message("\nTetrads found: ", nrow(tetrad_centres))

# Build exact 2 km tetrad squares around centroids.
tetrad_geom <- purrr::map2(
  tetrad_centres$easting,
  tetrad_centres$northing,
  make_tetrad_square,
  half_size = 1000
)

tetrad_sf <- sf::st_sf(
  tetrad_centres,
  geometry = sf::st_sfc(tetrad_geom, crs = 27700)
)

tetrad_area_m2 <- 2000 * 2000

# ============================================================
# 4. Inspect the already-unzipped TOW geodatabase and read all regions
# ============================================================

if (!dir.exists(tow_gdb)) {
  stop(
    "Cannot find the unzipped Trees Outside Woodland geodatabase: ",
    normalizePath(tow_gdb, mustWork = FALSE)
  )
}

message("\nUsing TOW geodatabase:")
message(tow_gdb)

tow_layers <- sf::st_layers(tow_gdb)
layer_names <- tow_layers$name

message("\nLayers in TOW geodatabase:")
print(tow_layers)

if (length(layer_names) == 0) {
  stop("No spatial layers were found in the TOW geodatabase: ", tow_gdb)
}

message(
  "\nReading ", length(layer_names), " regional TOW layers:\n",
  paste(layer_names, collapse = "\n")
)

# Read every regional layer. The bbox filter reduces the amount read where the
# GDAL driver supports it; read_tow_layer() falls back to the full layer if not.
tow_sf <- purrr::map(
  layer_names,
  function(layer_name) {
    message("\nReading regional layer: ", layer_name)

    read_tow_layer(
      gdb_path = tow_gdb,
      layer_name = layer_name,
      tetrad_sf = tetrad_sf
    ) |>
      dplyr::mutate(source_layer = layer_name)
  }
) |>
  dplyr::bind_rows()

message("\nCombined TOW features read: ", nrow(tow_sf))

# The following obsolete unzip/autodetection code is retained temporarily for
# reference but deliberately not run. It can be deleted once this version has
# been tested successfully.
if (FALSE) {

if (!file.exists(tow_zip_path)) {
  stop("Cannot find Trees Outside Woodland zip: ", tow_zip_path)
}

message("\nInspecting TOW zip file:")
message(tow_zip_path)

zip_listing <- tryCatch(
  utils::unzip(tow_zip_path, list = TRUE),
  error = function(e) {
    stop(
      "Could not list contents of TOW zip file: ", tow_zip_path,
      "\nOriginal error: ", conditionMessage(e)
    )
  }
)

message("\nFirst files listed in zip:")
print(utils::head(zip_listing$Name, 30))

# Save a listing so the archive structure can be checked without unzipping again.
zip_listing_csv <- file.path(checked_input_dir, "tow_zip_file_listing.csv")
readr::write_csv(zip_listing, zip_listing_csv)
message("\nSaved full zip file listing to:")
message(zip_listing_csv)

# Clean previous extraction folder so we do not accidentally reuse a stale or
# partial extraction from an earlier failed run.
if (dir.exists(tow_extract_dir)) {
  message("\nRemoving previous TOW extraction folder:")
  message(tow_extract_dir)
  unlink(tow_extract_dir, recursive = TRUE, force = TRUE)
}

dir.create(tow_extract_dir, recursive = TRUE, showWarnings = FALSE)

# Important: an Esri File Geodatabase is a directory ending .gdb. Some downloads
# zip the .gdb directory itself; others zip the internal a0000... files directly
# without the enclosing .gdb directory. If the zip contains loose a0000... files,
# we create the .gdb directory ourselves and unzip into it.
zip_names <- zip_listing$Name
zip_basenames <- basename(zip_names)

has_enclosing_gdb_dir <- any(grepl("\\.gdb/", zip_names, ignore.case = TRUE))
has_loose_gdb_files <- any(grepl("^a[0-9a-fA-F]+\\.gdb", zip_basenames))

if (has_loose_gdb_files && !has_enclosing_gdb_dir) {

  message("\nZip contains loose File Geodatabase files, not an enclosing .gdb folder.")
  message("Creating a .gdb folder and unzipping the archive into it.")

  gdb_path <- file.path(
    tow_extract_dir,
    "National_Trees_Outside_Woodland_Map.gdb"
  )

  dir.create(gdb_path, recursive = TRUE, showWarnings = FALSE)

  tryCatch(
    utils::unzip(tow_zip_path, exdir = gdb_path),
    error = function(e) {
      stop(
        "Failed to unzip loose geodatabase files into: ", gdb_path,
        "\nOriginal error: ", conditionMessage(e)
      )
    }
  )

  message("\nCreated geodatabase folder:")
  message(gdb_path)

} else {

  message("\nUnzipping TOW dataset to:")
  message(tow_extract_dir)

  tryCatch(
    utils::unzip(tow_zip_path, exdir = tow_extract_dir),
    error = function(e) {
      stop(
        "Failed to unzip TOW dataset: ", tow_zip_path,
        "\nOriginal error: ", conditionMessage(e)
      )
    }
  )

  find_gdb_dirs <- function(search_dir) {
    list.dirs(
      search_dir,
      recursive = TRUE,
      full.names = TRUE
    ) |>
      purrr::keep(~ grepl("\\.gdb$", .x, ignore.case = TRUE))
  }

  gdb_paths <- find_gdb_dirs(tow_extract_dir)

  # If the top-level zip contains nested zip files, unzip those too and search
  # again. This is rare, but harmless to support.
  if (length(gdb_paths) == 0) {
    nested_zip_paths <- list.files(
      tow_extract_dir,
      pattern = "\\.zip$",
      recursive = TRUE,
      full.names = TRUE,
      ignore.case = TRUE
    )

    if (length(nested_zip_paths) > 0) {
      message("\nNo .gdb found at first pass. Nested zip files found:")
      print(nested_zip_paths)

      for (nested_zip in nested_zip_paths) {
        nested_dir <- file.path(
          dirname(nested_zip),
          paste0(tools::file_path_sans_ext(basename(nested_zip)), "_unzipped")
        )

        dir.create(nested_dir, recursive = TRUE, showWarnings = FALSE)

        message("\nUnzipping nested zip:")
        message(nested_zip)
        message("to:")
        message(nested_dir)

        tryCatch(
          utils::unzip(nested_zip, exdir = nested_dir),
          error = function(e) {
            warning(
              "Could not unzip nested zip: ", nested_zip,
              "\nOriginal error: ", conditionMessage(e)
            )
          }
        )
      }

      gdb_paths <- find_gdb_dirs(tow_extract_dir)
    }
  }

  if (length(gdb_paths) == 0) {
    # Final fallback: if there are loose geodatabase files inside a subfolder,
    # wrap that folder as a .gdb by copying/moving its files into one.
    loose_gdb_files <- list.files(
      tow_extract_dir,
      pattern = "^a[0-9a-fA-F]+\\.gdb",
      recursive = TRUE,
      full.names = TRUE,
      ignore.case = TRUE
    )

    if (length(loose_gdb_files) > 0) {
      message("\nFound loose File Geodatabase files after extraction. Wrapping them in a .gdb folder.")

      gdb_path <- file.path(
        tow_extract_dir,
        "National_Trees_Outside_Woodland_Map.gdb"
      )

      dir.create(gdb_path, recursive = TRUE, showWarnings = FALSE)
      file.copy(loose_gdb_files, gdb_path, overwrite = TRUE)

    } else {
      spatial_files <- list.files(
        tow_extract_dir,
        pattern = "\\.(gpkg|shp)$",
        recursive = TRUE,
        full.names = TRUE,
        ignore.case = TRUE
      )

      message("\nNo .gdb folder found after recursive unzip.")
      message("Extracted folder contents:")
      extracted_listing <- list.files(
        tow_extract_dir,
        recursive = TRUE,
        full.names = FALSE
      )
      print(utils::head(extracted_listing, 100))

      if (length(spatial_files) == 0) {
        stop(
          "No .gdb, .gpkg, or .shp spatial dataset found after unzipping: ",
          tow_extract_dir,
          "\nCheck the saved zip listing here: ", zip_listing_csv
        )
      }

      message("\nNo .gdb found, but other spatial files were found. Using the first one:")
      print(spatial_files)

      gdb_path <- spatial_files[1]
    }

  } else {

    if (length(gdb_paths) > 1) {
      message("\nMultiple .gdb folders found; using the first one:")
      print(gdb_paths)
    }

    gdb_path <- gdb_paths[1]
  }
}

message("\nUsing TOW spatial dataset:")
message(gdb_path)

layers <- sf::st_layers(gdb_path)
layer_tbl <- tibble::as_tibble(layers$layers)

message("\nLayers in TOW spatial dataset:")
print(layer_tbl)

tow_gdb <- file.path(
  "dj_data",
  "inherited_data",
  "Trees_Outside_Woodland.gdb"
)

if (!dir.exists(tow_gdb)) {
  stop(
    "Trees Outside Woodland folder not found at: ",
    normalizePath(tow_gdb, mustWork = FALSE)
  )
}


tow_layers <- sf::st_layers(tow_gdb)

layer_names <- tow_layers$name

if (length(layer_names) == 0) {
  stop(
    "No layers were found in the Trees Outside Woodland geodatabase. ",
    "Check that tow_gdb points to the extracted .gdb folder."
  )
}

message(
  "Reading ", length(layer_names), " Trees Outside Woodland layers:\n",
  paste(layer_names, collapse = "\n")
)

tow <- purrr::map(
  layer_names,
  \(layer_name) {
    message("Reading: ", layer_name)
    
    sf::st_read(
      dsn   = tow_gdb,
      layer = layer_name,
      quiet = TRUE
    ) |>
      dplyr::mutate(source_layer = layer_name)
  }
) |>
  dplyr::bind_rows()

tow <- tow |>
  sf::st_make_valid()

print(tow)
print(sf::st_geometry_type(tow))

}

# ============================================================
# 5. Read TOW polygons and prepare attributes
# ============================================================

if (nrow(tow_sf) == 0) {
  stop("TOW layer read successfully, but no features overlapped the tetrad bbox.")
}

message("\nTOW features read: ", nrow(tow_sf))
message("TOW CRS: ", sf::st_crs(tow_sf)$input)

if (is.na(sf::st_crs(tow_sf))) {
  stop("TOW layer has no CRS. Please inspect it before continuing.")
}

if (sf::st_crs(tow_sf)$epsg != 27700) {
  message("Transforming TOW layer to EPSG:27700...")
  tow_sf <- sf::st_transform(tow_sf, 27700)
}

# Keep polygonal features only.
tow_sf <- suppressWarnings(sf::st_collection_extract(tow_sf, "POLYGON"))

# Make invalid geometries valid if needed. This can take a while, but prevents
# intersection errors.
invalid_n <- sum(!sf::st_is_valid(tow_sf))
if (invalid_n > 0) {
  message("Making invalid TOW geometries valid: ", invalid_n)
  tow_sf <- sf::st_make_valid(tow_sf)
  tow_sf <- suppressWarnings(sf::st_collection_extract(tow_sf, "POLYGON"))
}

# Find optional type/class column.
tow_class_col <- intersect(tow_class_candidates, names(tow_sf))[1]
if (length(tow_class_col) == 0 || is.na(tow_class_col)) {
  tow_class_col <- NA_character_
  message("\nNo obvious TOW class/type column found. Aggregating total TOW cover only.")
} else {
  message("\nUsing TOW class/type column: ", tow_class_col)
}

if (!is.na(tow_class_col)) {
  tow_sf <- tow_sf |>
    mutate(
      tow_class_raw = as.character(.data[[tow_class_col]]),
      tow_class = clean_names_for_vars(tow_class_raw)
    )
} else {
  tow_sf <- tow_sf |>
    mutate(
      tow_class_raw = "all_tow",
      tow_class = "all_tow"
    )
}

# Drop non-essential attributes before intersection to reduce memory.
tow_sf_small <- tow_sf |>
  select(tow_class_raw, tow_class)

# ============================================================
# 6. Exact intersection and aggregation by tetrad
# ============================================================

message("\nIntersecting TOW polygons with tetrads. This may take a while...")

# st_intersection gives exact overlap area by tetrad.
tow_intersections <- suppressWarnings(
  sf::st_intersection(
    tetrad_sf |> select(tetrad_id),
    tow_sf_small
  )
)

if (nrow(tow_intersections) == 0) {
  warning("No TOW polygons intersected any tetrad. Output will contain zeros.")

  tow_by_tetrad <- tetrad_centres |>
    mutate(
      tow_area_m2 = 0,
      tow_area_ha = 0,
      tow_cover_pct = 0
    )

} else {

  tow_intersections <- tow_intersections |>
    mutate(
      intersect_area_m2 = as.numeric(sf::st_area(geometry))
    ) |>
    sf::st_drop_geometry()

  tow_total <- tow_intersections |>
    group_by(tetrad_id) |>
    summarise(
      tow_area_m2 = sum(intersect_area_m2, na.rm = TRUE),
      .groups = "drop"
    ) |>
    mutate(
      tow_area_ha = tow_area_m2 / 10000,
      tow_cover_pct = 100 * tow_area_m2 / tetrad_area_m2
    )

  if (!is.na(tow_class_col)) {
    tow_by_class <- tow_intersections |>
      group_by(tetrad_id, tow_class) |>
      summarise(
        area_m2 = sum(intersect_area_m2, na.rm = TRUE),
        .groups = "drop"
      ) |>
      mutate(
        area_ha = area_m2 / 10000,
        cover_pct = 100 * area_m2 / tetrad_area_m2
      ) |>
      select(tetrad_id, tow_class, area_ha, cover_pct) |>
      pivot_wider(
        names_from = tow_class,
        values_from = c(area_ha, cover_pct),
        names_glue = "tow_{tow_class}_{.value}",
        values_fill = 0
      )
  } else {
    tow_by_class <- tibble(tetrad_id = character())
  }

  tow_by_tetrad <- tetrad_centres |>
    left_join(tow_total, by = "tetrad_id") |>
    left_join(tow_by_class, by = "tetrad_id") |>
    mutate(
      across(
        starts_with("tow_"),
        ~ tidyr::replace_na(.x, 0)
      )
    )
}

# Cap tiny topology overshoots caused by geometry precision.
tow_by_tetrad <- tow_by_tetrad |>
  mutate(
    tow_cover_pct = pmin(tow_cover_pct, 100),
    tow_area_m2 = pmin(tow_area_m2, tetrad_area_m2),
    tow_area_ha = tow_area_m2 / 10000
  )

message("\nTOW tetrad summary:")
print(
  tow_by_tetrad |>
    summarise(
      n_tetrads = n(),
      n_with_tow = sum(tow_cover_pct > 0, na.rm = TRUE),
      mean_tow_cover_pct = mean(tow_cover_pct, na.rm = TRUE),
      median_tow_cover_pct = median(tow_cover_pct, na.rm = TRUE),
      q95_tow_cover_pct = quantile(tow_cover_pct, 0.95, na.rm = TRUE),
      max_tow_cover_pct = max(tow_cover_pct, na.rm = TRUE)
    )
)

# ============================================================
# 7. Save TOW tetrad summary
# ============================================================

saveRDS(tow_by_tetrad, out_tow_rds)
write_csv(tow_by_tetrad, out_tow_csv)

message("\nSaved TOW tetrad summary to:")
message(out_tow_rds)
message(out_tow_csv)

# ============================================================
# 8. Add TOW variables to current checked input
# ============================================================

tow_predictor_cols <- tow_by_tetrad |>
  select(tetrad_id, starts_with("tow_"))

checked_with_tow <- checked_tbl_no_geom |>
  select(-any_of(names(tow_predictor_cols)[names(tow_predictor_cols) != "tetrad_id"])) |>
  left_join(tow_predictor_cols, by = "tetrad_id") |>
  mutate(
    across(
      starts_with("tow_"),
      ~ tidyr::replace_na(.x, 0)
    )
  )

saveRDS(checked_with_tow, out_checked_with_tow)

message("\nSaved checked input with TOW predictors to:")
message(out_checked_with_tow)

# ============================================================
# 9. Add TOW variables to future-climate input, if present
# ============================================================

if (file.exists(future_input_path)) {

  future_tbl <- readRDS(future_input_path)

  if (inherits(future_tbl, "sf")) {
    future_tbl_no_geom <- sf::st_drop_geometry(future_tbl)
  } else {
    future_tbl_no_geom <- future_tbl
  }

  if (!"tetrad_id" %in% names(future_tbl_no_geom)) {
    warning("Future climate input exists but has no tetrad_id; skipping TOW join to future input.")
  } else {
    future_with_tow <- future_tbl_no_geom |>
      select(-any_of(names(tow_predictor_cols)[names(tow_predictor_cols) != "tetrad_id"])) |>
      left_join(tow_predictor_cols, by = "tetrad_id") |>
      mutate(
        across(
          starts_with("tow_"),
          ~ tidyr::replace_na(.x, 0)
        )
      )

    saveRDS(future_with_tow, out_future_with_tow)

    message("\nSaved future-climate input with TOW predictors to:")
    message(out_future_with_tow)
  }

} else {
  message("\nFuture-climate input not found, so no future TOW file was written:")
  message(future_input_path)
}

# ============================================================
# 10. Finish
# ============================================================

cat("\n\n============================================================\n")
cat("Trees Outside Woodland tetrad aggregation complete\n")
cat("============================================================\n\n")

cat("Main predictor to consider in GAMs:\n")
cat("  tow_cover_pct\n\n")

cat("Useful files created:\n")
cat(out_tow_rds, "\n")
cat(out_checked_with_tow, "\n")
if (file.exists(out_future_with_tow)) cat(out_future_with_tow, "\n")
cat("\n")
