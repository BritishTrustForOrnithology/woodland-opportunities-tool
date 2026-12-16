# Assemble the tetrad-level model data (environment + Bird Atlas) and fit the
# nine Great Britain negative binomial GAMs.
suppressPackageStartupMessages({
  library(dplyr); library(readr); library(tibble); library(mgcv)
})
project_dir <- Sys.getenv("WO_DATA_DIR", "model_data")
suppressPackageStartupMessages({library(purrr); library(tidyr)})
source("analysis/00_formulas.R")
environment_input_path <- file.path(project_dir, "dj_data/checked_inputs/March_July_climate_ssp245",
  "2km_res_combined_data_March_July_climate_corrected_complete.rds")
bird_input_path <- file.path(project_dir, "data/raw/bird/Woodland_bird_atlas_data.rds")
model_dir <- file.path(project_dir, "dj_models/fitted_gam_models_no_coords")
diagnostic_dir <- file.path(project_dir, "dj_models/model_diagnostics/gb")
dir.create(model_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(diagnostic_dir, recursive = TRUE, showWarnings = FALSE)
joined_data_output <- file.path(diagnostic_dir, "model_data.rds")

# ------------------------------------------------------------
# 2. Read and validate the corrected environmental predictors
# ------------------------------------------------------------

message("Reading completed March-July environmental predictors...")

environment_data <- readRDS(environment_input_path)

if (inherits(environment_data, "sf")) {
  if (!requireNamespace("sf", quietly = TRUE)) {
    stop("The environmental input is an sf object, but package 'sf' is unavailable.")
  }
  environment_data <- sf::st_drop_geometry(environment_data)
}

required_environment_columns <- c(
  "tetrad_id", "easting", "northing",
  "temp_21", "precip_21", "temp_61", "precip_61",
  "temp_breed_21", "precip_breed_21",
  "temp_breed_61", "precip_breed_61",
  "elevation"
)

missing_environment_columns <- setdiff(
  required_environment_columns,
  names(environment_data)
)

if (length(missing_environment_columns) > 0) {
  stop(
    "The completed environmental dataset is missing: ",
    paste(missing_environment_columns, collapse = ", ")
  )
}

environment_data <- environment_data |>
  mutate(
    tetrad_id = trimws(as.character(tetrad_id)),
    easting = as.numeric(easting),
    northing = as.numeric(northing)
  )

if (anyDuplicated(environment_data$tetrad_id)) {
  stop("The environmental dataset contains duplicate tetrad IDs.")
}

climate_consistency_check <- environment_data |>
  summarise(
    n = n(),
    n_temp_21_mismatch = sum(
      !is.na(temp_21) & !is.na(temp_breed_21) &
        abs(temp_21 - temp_breed_21) > 0.00000001
    ),
    n_precip_21_mismatch = sum(
      !is.na(precip_21) & !is.na(precip_breed_21) &
        abs(precip_21 - precip_breed_21) > 0.00000001
    ),
    n_temp_61_mismatch = sum(
      !is.na(temp_61) & !is.na(temp_breed_61) &
        abs(temp_61 - temp_breed_61) > 0.00000001
    ),
    n_precip_61_mismatch = sum(
      !is.na(precip_61) & !is.na(precip_breed_61) &
        abs(precip_61 - precip_breed_61) > 0.00000001
    )
  )

if (any(unlist(climate_consistency_check[1, -1], use.names = FALSE) > 0)) {
  stop(
    "The model-facing climate columns do not exactly match the corrected ",
    "March-July columns. Do not fit the models from this file."
  )
}

if (any(environment_data$precip_21 == 0, na.rm = TRUE) ||
    any(environment_data$precip_61 == 0, na.rm = TRUE)) {
  stop(
    "At least one tetrad has zero March-July precipitation. Inspect the ",
    "05d quality outputs before fitting."
  )
}

# Create readable woodland aliases when only the original NatCap names exist.
alias_sources <- c(
  young_low_canopy_ha = "areahtless5m",
  woodland_patch_size = "patchareamean",
  canopy_roughness = "tri"
)

for (alias_name in names(alias_sources)) {
  source_name <- unname(alias_sources[[alias_name]])

  if (!alias_name %in% names(environment_data)) {
    if (!source_name %in% names(environment_data)) {
      stop(
        "Neither '", alias_name, "' nor its source field '",
        source_name, "' occurs in the completed environmental dataset."
      )
    }
    environment_data[[alias_name]] <- as.numeric(
      environment_data[[source_name]]
    )
  }
}

# ------------------------------------------------------------
# 3. Prepare the nine Bird Atlas responses
# ------------------------------------------------------------

message("Reading and aggregating the nine Bird Atlas responses...")

bird_data <- readRDS(bird_input_path)

if (inherits(bird_data, "sf")) {
  if (!requireNamespace("sf", quietly = TRUE)) {
    stop("The bird input is an sf object, but package 'sf' is unavailable.")
  }
  bird_data <- sf::st_drop_geometry(bird_data)
}

if (all(c("tenkm", "tetlet") %in% names(bird_data))) {
  tenkm_value <- trimws(as.character(bird_data$tenkm))
  tetlet_value <- trimws(as.character(bird_data$tetlet))

  bird_data$tetrad_id <- ifelse(
    is.na(tenkm_value) | tenkm_value == "" |
      is.na(tetlet_value) | tetlet_value == "",
    NA_character_,
    paste0(tenkm_value, tetlet_value)
  )
} else if ("tetrad_id" %in% names(bird_data)) {
  bird_data$tetrad_id <- trimws(as.character(bird_data$tetrad_id))
} else if ("tetrad" %in% names(bird_data)) {
  bird_data$tetrad_id <- trimws(as.character(bird_data$tetrad))
} else {
  stop("Could not identify a tetrad ID in the Bird Atlas input.")
}

if ("season" %in% names(bird_data)) {
  bird_data <- bird_data |>
    filter(toupper(trimws(as.character(season))) == "B")
}

species_codes <- species_lookup$species_code
missing_response_columns <- setdiff(species_codes, names(bird_data))

if (length(missing_response_columns) > 0) {
  stop(
    "The Bird Atlas input is missing these response columns: ",
    paste(missing_response_columns, collapse = ", ")
  )
}

numeric_safely <- function(x) {
  suppressWarnings(as.numeric(as.character(x)))
}

maximum_finite <- function(x) {
  x <- numeric_safely(x)
  finite_values <- x[is.finite(x)]
  if (length(finite_values) == 0) return(NA_real_)
  max(finite_values)
}

# If the raw object contains repeated Atlas visits, this reproduces the
# established response: maximum breeding-season value within each tetrad.
bird_by_tetrad <- bird_data |>
  filter(!is.na(tetrad_id), tetrad_id != "") |>
  group_by(tetrad_id) |>
  summarise(
    across(all_of(species_codes), maximum_finite),
    .groups = "drop"
  )

model_data <- environment_data |>
  select(-any_of(species_codes)) |>
  inner_join(bird_by_tetrad, by = "tetrad_id")

if (nrow(model_data) == 0) {
  stop("No Bird Atlas tetrads matched the completed environmental dataset.")
}

saveRDS(model_data, joined_data_output, compress = FALSE)

for (species in species_lookup$species_code) {
  formula <- species_formula(species)
  data <- model_data[stats::complete.cases(as.data.frame(model_data)[, all.vars(formula)]), ]
  message("Fitting ", species, " (n = ", nrow(data), ")")
  saveRDS(fit_gam(formula, data), file.path(model_dir, paste0("GAM_", species, "_no_coords.rds")))
}
