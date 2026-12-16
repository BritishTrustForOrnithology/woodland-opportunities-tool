# Trees outside woodland (England): compare models with and without the
# predictor (five random five-fold splits), fit the retained models and write
# the Table 5 validation scores.
suppressPackageStartupMessages({
  library(dplyr); library(readr); library(tibble); library(mgcv)
})
project_dir <- Sys.getenv("WO_DATA_DIR", "model_data")
suppressPackageStartupMessages(library(sf))
source("analysis/00_formulas.R")
diagnostic_dir <- file.path(project_dir, "dj_models/model_diagnostics/england_TOW_March_July")
model_dir <- file.path(project_dir, "dj_models/fitted_gam_models_england_TOW_March_July")
boundary_dir <- file.path(project_dir, "dj_data/LNRS")
dir.create(diagnostic_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(model_dir, recursive = TRUE, showWarnings = FALSE)

analysis_data_path <- file.path(project_dir, "dj_models/model_diagnostics/gb/model_data.rds")
tow_path <- file.path(project_dir, "dj_data/checked_inputs/trees_outside_woodland_by_tetrad.rds")

find_england_boundary <- function() {
  boundary_dir <- file.path(project_dir, "dj_data/LNRS")
  candidates <- list.files(
    boundary_dir,
    pattern = "\\.shp$",
    full.names = TRUE,
    recursive = TRUE,
    ignore.case = TRUE
  )
  preferred <- candidates[grepl(
    "Local_Nature_Recovery_Strategy_Areas_England",
    basename(candidates),
    ignore.case = TRUE
  )]
  if (length(preferred) > 0L) return(preferred[[1]])
  if (length(candidates) == 0L) {
    stop("No England/LNRS shapefile found under: ", boundary_dir)
  }
  candidates[[1]]
}

# Redstart's England model uses its formula without low-canopy cover and
# canopy roughness, which were added to the Great Britain model only
england_formula <- function(species) {
  formula <- species_formula(species)
  if (species == "RT") {
    terms <- attr(stats::terms(formula), "term.labels")
    formula <- stats::reformulate(
      terms[!grepl("young_low_canopy_ha|canopy_roughness", terms)], response = "RT")
  }
  formula
}

# Row order before the random split. Rows are grouped into five sets of
# 50 km blocks; this fixes the order, and so the random folds behind Table 5
block_order <- function(data) {
  block <- paste(floor(data$easting / 50000), floor(data$northing / 50000), sep = "_")
  blocks <- dplyr::count(tibble(block = block), block, name = "n")
  set.seed(7092026)
  blocks <- dplyr::arrange(dplyr::mutate(blocks, tie = stats::runif(dplyr::n())), dplyr::desc(n), tie)
  totals <- rep(0L, 5)
  group <- integer(nrow(blocks))
  for (i in seq_len(nrow(blocks))) {
    choices <- which(totals == min(totals))
    group[i] <- sample(choices, 1L)
    totals[group[i]] <- totals[group[i]] + blocks$n[i]
  }
  order(group[match(block, blocks$block)])
}

message("Reading corrected March-July analysis data and TOW coverage...")
analysis_data <- readRDS(analysis_data_path)
if (inherits(analysis_data, "sf")) analysis_data <- st_drop_geometry(analysis_data)
tow_data <- readRDS(tow_path)
if (inherits(tow_data, "sf")) tow_data <- st_drop_geometry(tow_data)

if (!all(c("tetrad_id", "tow_cover_pct") %in% names(tow_data))) {
  stop("TOW data must contain tetrad_id and tow_cover_pct.")
}

tow_data <- tow_data |>
  transmute(
    tetrad_id = trimws(as.character(.data$tetrad_id)),
    tow_cover_pct = as.numeric(.data$tow_cover_pct)
  ) |>
  distinct(.data$tetrad_id, .keep_all = TRUE)

analysis_data <- analysis_data |>
  mutate(tetrad_id = trimws(as.character(.data$tetrad_id))) |>
  select(-any_of("tow_cover_pct")) |>
  left_join(tow_data, by = "tetrad_id")

boundary <- st_read(find_england_boundary(), quiet = TRUE) |>
  st_transform(27700)
points <- analysis_data |>
  filter(is.finite(.data$easting), is.finite(.data$northing)) |>
  st_as_sf(coords = c("easting", "northing"), crs = 27700, remove = FALSE)
in_england <- lengths(st_intersects(points, boundary, sparse = TRUE)) > 0

england_data <- points[in_england, ]

if (any(england_data$tow_cover_pct < 0 | england_data$tow_cover_pct > 100)) {
  stop("tow_cover_pct contains values outside 0-100.")
}

england_data <- as.data.frame(england_data)
england_data$geometry <- NULL
england_data <- england_data[is.finite(england_data$tow_cover_pct), ]
england_data <- england_data[block_order(england_data), ]

splits <- list()
for (species in species_lookup$species_code) {
  without_formula <- england_formula(species)
  with_formula <- update(without_formula, . ~ . + s(tow_cover_pct, k = 6))
  data <- england_data[stats::complete.cases(england_data[, all.vars(with_formula)]), ]
  y <- data[[species]]
  for (seed in 1:5) {
    a <- cv_scores(y, random_cv(without_formula, data, seed))
    b <- cv_scores(y, random_cv(with_formula, data, seed))
    splits[[paste(species, seed)]] <- tibble(species_code = species, seed = seed,
      r2_without = a[["r2"]], r2_with = b[["r2"]], rho_with = b[["rho"]],
      relative_gain_pct = 100 * (b[["r2"]] - a[["r2"]]) / abs(a[["r2"]]))
  }
  message("Finished ", species)
}
splits <- bind_rows(splits)
write_csv(splits, file.path(diagnostic_dir, "england_TOW_five_split_validation.csv"))

# Retention rule: R2 up by at least 2% (relative) in at least three of five
# splits, and Spearman's rho of at least 0.30 (excludes Wood Warbler)
selection <- splits |>
  group_by(species_code) |>
  summarise(splits_passed = sum(relative_gain_pct >= 2), rho = rho_with[seed == 1], .groups = "drop") |>
  filter(splits_passed >= 3, round(rho, 2) >= 0.30) |>
  left_join(species_lookup, by = "species_code") |>
  mutate(selected_TOW_model_path = file.path(model_dir, paste0("GAM_", species_code, "_England_with_TOW.rds")))

for (i in seq_len(nrow(selection))) {
  species <- selection$species_code[i]
  with_formula <- update(england_formula(species), . ~ . + s(tow_cover_pct, k = 6))
  data <- england_data[stats::complete.cases(england_data[, all.vars(with_formula)]), ]
  saveRDS(fit_gam(adapt_formula(with_formula, data), data), selection$selected_TOW_model_path[i])
}
write_csv(selection, file.path(diagnostic_dir, "nine_species_England_TOW_final_model_selection.csv"))
print(splits |> filter(seed == 1) |> as.data.frame())
print(as.data.frame(selection))
