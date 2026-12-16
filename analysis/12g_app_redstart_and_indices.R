# ============================================================
# 12g_app_redstart_and_indices.R
#
# Rebuilds the app data affected by the refitted Redstart model, without
# re-running the full preprocessing chain:
#   - Redstart baseline and change rasters (we/baseline, we/change)
#   - Redstart rows of management_raster_lookup.rds
#   - grouped woodland-bird index rasters and woodland_bird_index_lookup.rds
#
# Redstart is dropped from the low-canopy woodland scenario: it has no
# change raster or lookup row for that scenario, and in the grouped indices
# its value stays at baseline for that scenario.
#
# Everything is built in a staging folder first. The same code is also run for
# the other eight species and the Shrub-favouring index (no Redstart), and the
# results are compared with the files already deployed, to prove the method
# reproduces the existing app data. Set APPLY <- TRUE to copy to deployment.
# ============================================================

suppressPackageStartupMessages({
  library(dplyr); library(purrr); library(tibble); library(terra)
})
options(scipen = 999)

APPLY <- identical(Sys.getenv("APPLY_RT_UPDATE"), "TRUE")

project_dir <- Sys.getenv("WO_DATA_DIR", "model_data")
deploy_dir <- Sys.getenv("WO_APP_DIR", getwd())
pred_dir <- file.path(project_dir, "dj_outputs/predictions/seven_woodland_scenarios_v2")
stage_dir <- file.path(project_dir, "dj_outputs/app_update_Redstart_stage")
dir.create(file.path(stage_dir, "we/baseline"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(stage_dir, "we/change"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(stage_dir, "we/indices"), recursive = TRUE, showWarnings = FALSE)

scenario_ids <- c("baseline", "broadleaved_expansion", "conifer_expansion",
                  "scattered_regeneration", "ancient_type_expansion")
scenario_short <- c(broadleaved_expansion = "broadleaved_expansion",
                    conifer_expansion = "conifer_expansion",
                    scattered_regeneration = "young_low_canopy",
                    ancient_type_expansion = "structurally_complex")
climate_ids <- c("current", "future_2061_2080")
climate_short <- c(current = "current", future_2061_2080 = "future")
species_all <- c("BF", "GW", "MT", "RT", "SF", "ST", "TP", "WO", "WW")

# Species that have no low-canopy scenario
no_low_canopy <- "RT"

# ------------------------------------------------------------
# Predictions
# ------------------------------------------------------------
combos <- tidyr::crossing(climate_id = climate_ids, scenario_id = scenario_ids)

read_pred <- function(climate_id, scenario_id) {
  d <- readRDS(file.path(pred_dir, paste0("predictions_", climate_id, "__", scenario_id, ".rds")))
  d |>
    transmute(
      tetrad_id = as.character(tetrad_id), easting = as.numeric(easting),
      northing = as.numeric(northing), species = as.character(species),
      prediction = pmax(as.numeric(prediction), 0),
      baseline_prediction = pmax(as.numeric(baseline_prediction), 0),
      absolute_change = as.numeric(absolute_change)
    ) |>
    filter(species %in% species_all, is.finite(easting), is.finite(northing), is.finite(prediction))
}
preds <- pmap(combos, function(climate_id, scenario_id) read_pred(climate_id, scenario_id))
names(preds) <- paste(combos$climate_id, combos$scenario_id, sep = "__")

included <- function(species, scenario_id) !(species %in% no_low_canopy && scenario_id == "scattered_regeneration")

# ------------------------------------------------------------
# Per-species scales (as in script 14)
# ------------------------------------------------------------
q99_species <- map_dfr(climate_ids, function(cl) {
  preds[[paste(cl, "baseline", sep = "__")]] |>
    group_by(species) |>
    summarise(q99_file = quantile(prediction, 0.99, names = FALSE),
              max_file = max(prediction), .groups = "drop")
}) |>
  group_by(species) |>
  summarise(q99_species = max(q99_file), .groups = "drop")

baseline_q95 <- map_dfr(climate_ids, function(cl) {
  preds[[paste(cl, "baseline", sep = "__")]] |>
    group_by(species) |>
    summarise(baseline_q95_reference = quantile(baseline_prediction, 0.95, names = FALSE), .groups = "drop") |>
    mutate(climate_id = cl)
})

display_limit <- map_dfr(seq_len(nrow(combos)), function(i) {
  cl <- combos$climate_id[i]; sc <- combos$scenario_id[i]
  if (sc == "baseline") return(NULL)
  preds[[paste(cl, sc, sep = "__")]] |>
    group_by(species) |>
    summarise(q95 = quantile(abs(absolute_change), 0.95, names = FALSE),
              mx = max(abs(absolute_change)), .groups = "drop") |>
    filter(map_lgl(species, included, scenario_id = sc)) |>
    mutate(climate_id = cl)
}) |>
  group_by(species, climate_id) |>
  summarise(display_absolute_change_limit = max(q95),
            max_absolute_change = max(mx), .groups = "drop")

# ------------------------------------------------------------
# Lookup rows
# ------------------------------------------------------------
old_lookup <- readRDS(file.path(deploy_dir, "data/lookups/management_raster_lookup.rds"))

make_row <- function(sp, cl, sc) {
  d <- preds[[paste(cl, sc, sep = "__")]] |> filter(species == sp) |>
    mutate(pct = if_else(baseline_prediction > 0,
                         100 * (prediction - baseline_prediction) / baseline_prediction, NA_real_))
  bq95 <- baseline_q95$baseline_q95_reference[baseline_q95$species == sp & baseline_q95$climate_id == cl]
  tibble(
    species = sp, climate_id = cl, scenario_id = sc,
    q99_species = q99_species$q99_species[q99_species$species == sp],
    display_absolute_change_limit = display_limit$display_absolute_change_limit[
      display_limit$species == sp & display_limit$climate_id == cl],
    baseline_q95_reference = bq95,
    q95_abs_scaled_change = quantile(abs(100 * d$absolute_change / bq95), 0.95, names = FALSE),
    maximum_absolute_change = max(abs(d$absolute_change)),
    n_tetrads = nrow(d),
    min_prediction = min(d$prediction), mean_prediction = mean(d$prediction),
    median_prediction = median(d$prediction),
    q95_prediction = quantile(d$prediction, 0.95, names = FALSE),
    q99_prediction = quantile(d$prediction, 0.99, names = FALSE),
    max_prediction = max(d$prediction),
    mean_baseline_prediction = mean(d$baseline_prediction),
    total_prediction = sum(d$prediction),
    total_baseline_prediction = sum(d$baseline_prediction),
    percent_change_in_total = if (sum(d$baseline_prediction) > 0)
      100 * (sum(d$prediction) - sum(d$baseline_prediction)) / sum(d$baseline_prediction) else NA_real_,
    min_tetrad_percent_change = if (all(is.na(d$pct))) NA_real_ else min(d$pct, na.rm = TRUE),
    mean_tetrad_percent_change = if (all(is.na(d$pct))) NA_real_ else mean(d$pct, na.rm = TRUE),
    max_tetrad_percent_change = if (all(is.na(d$pct))) NA_real_ else max(d$pct, na.rm = TRUE),
    n_percent_change_unavailable = sum(is.na(d$pct))
  )
}

numeric_cols <- c("q99_species", "display_absolute_change_limit", "baseline_q95_reference",
                  "q95_abs_scaled_change", "maximum_absolute_change", "n_tetrads",
                  "min_prediction", "mean_prediction", "median_prediction", "q95_prediction",
                  "q99_prediction", "max_prediction", "mean_baseline_prediction",
                  "total_prediction", "total_baseline_prediction", "percent_change_in_total",
                  "min_tetrad_percent_change", "mean_tetrad_percent_change",
                  "max_tetrad_percent_change", "n_percent_change_unavailable")

new_rows <- pmap_dfr(
  tidyr::crossing(sp = species_all, cl = climate_ids, sc = scenario_ids) |>
    filter(map2_lgl(sp, sc, included)),
  function(sp, cl, sc) make_row(sp, cl, sc)
)

# Validation: every non-Redstart row must reproduce the deployed row
chk <- old_lookup |>
  select(species, climate_id, scenario_id, all_of(numeric_cols)) |>
  inner_join(new_rows, by = c("species", "climate_id", "scenario_id"), suffix = c(".old", ".new"))
bad <- map_dfr(numeric_cols, function(cn) {
  a <- chk[[paste0(cn, ".old")]]; b <- chk[[paste0(cn, ".new")]]
  ok <- is.na(a) & is.na(b) | (!is.na(a) & !is.na(b) & abs(a - b) <= 1e-6 * pmax(1, abs(a)))
  chk[!ok & chk$species != "RT", c("species", "climate_id", "scenario_id")] |> mutate(column = cn)
})
message("Non-Redstart lookup rows compared: ", sum(chk$species != "RT"),
        "; mismatching cells: ", nrow(bad))
if (nrow(bad) > 0) { print(bad); stop("Lookup logic does not reproduce the deployed lookup.") }

updated_lookup <- old_lookup |>
  filter(!(species == "RT" & scenario_id == "scattered_regeneration"))
key <- paste(updated_lookup$species, updated_lookup$climate_id, updated_lookup$scenario_id)
newkey <- paste(new_rows$species, new_rows$climate_id, new_rows$scenario_id)
for (i in which(updated_lookup$species == "RT")) {
  nr <- new_rows[match(key[i], newkey), ]
  for (cn in numeric_cols) updated_lookup[[cn]][i] <- nr[[cn]]
}
# RT's baseline_q95_reference/q99 must be the same on every RT row
saveRDS(updated_lookup, file.path(stage_dir, "management_raster_lookup.rds"))

# ------------------------------------------------------------
# Rasters
# ------------------------------------------------------------
make_raster <- function(d, value_col) {
  r <- terra::rast(d |> transmute(easting, northing, v = .data[[value_col]]),
                   type = "xyz", crs = "EPSG:27700")
  terra::project(r, "EPSG:3857", method = "bilinear")
}
write_sp_rasters <- function(sp, out_base, out_change) {
  for (cl in climate_ids) {
    d <- preds[[paste(cl, "baseline", sep = "__")]] |> filter(species == sp)
    terra::writeRaster(make_raster(d, "prediction"),
      file.path(out_base, paste0(sp, "_", climate_short[[cl]], ".tif")), overwrite = TRUE,
      gdal = c("COMPRESS=DEFLATE", "PREDICTOR=2", "ZLEVEL=6"))
    for (sc in setdiff(scenario_ids, "baseline")) {
      if (!included(sp, sc)) next
      d <- preds[[paste(cl, sc, sep = "__")]] |> filter(species == sp)
      terra::writeRaster(make_raster(d, "absolute_change"),
        file.path(out_change, paste0(sp, "_", climate_short[[cl]], "_", scenario_short[[sc]], ".tif")),
        overwrite = TRUE, datatype = "FLT4S",
        gdal = c("COMPRESS=DEFLATE", "PREDICTOR=3", "ZLEVEL=6"))
    }
  }
}
for (sp in species_all) write_sp_rasters(sp, file.path(stage_dir, "we/baseline"), file.path(stage_dir, "we/change"))

compare_rasters <- function(new_path, old_path) {
  a <- terra::rast(new_path); b <- terra::rast(old_path)
  geom <- isTRUE(terra::compareGeom(a, b, stopOnError = FALSE))
  va <- terra::values(a, mat = FALSE); vb <- terra::values(b, mat = FALSE)
  both <- is.finite(va) & is.finite(vb)
  list(geom = geom, na_same = identical(is.na(va), is.na(vb)),
       max_diff = if (any(both)) max(abs(va[both] - vb[both])) else NA_real_)
}
rs <- map_dfr(setdiff(species_all, "RT"), function(sp) {
  f <- list.files(file.path(stage_dir, "we"), pattern = paste0("^", sp, "_.*tif$"), recursive = TRUE)
  map_dfr(f, function(rel) {
    r <- compare_rasters(file.path(stage_dir, "we", rel), file.path(deploy_dir, "data/rasters/we", rel))
    tibble(file = rel, geom = r$geom, na_same = r$na_same, max_diff = r$max_diff)
  })
})
message("Non-Redstart rasters compared: ", nrow(rs), "; max difference: ", max(rs$max_diff, na.rm = TRUE),
        "; geometry mismatches: ", sum(!rs$geom), "; NA-pattern mismatches: ", sum(!rs$na_same))
if (any(!rs$geom) || any(!rs$na_same) || max(rs$max_diff, na.rm = TRUE) > 1e-5) {
  stop("Raster method does not reproduce deployed rasters.")
}

# ------------------------------------------------------------
# Grouped indices (as in 05b: mean of member abundances / species reference)
# ------------------------------------------------------------
index_members <- list(
  declining_woodland_bird_index = c("BF", "SF", "RT", "MT", "ST", "WO", "WW", "GW", "TP"),
  shrub_favouring_bird_index = c("BF", "WW", "GW", "TP"),
  mature_woodland_bird_index = c("SF", "RT", "MT", "ST", "WO")
)
old_idx <- readRDS(file.path(deploy_dir, "data/lookups/woodland_bird_index_lookup.rds"))
stage_rast <- function(sp, cl, sc) {
  # Stage rasters hold baseline and change; abundance = baseline + change.
  base <- terra::rast(file.path(stage_dir, "we/baseline", paste0(sp, "_", climate_short[[cl]], ".tif")))
  if (sc == "baseline" || !included(sp, sc)) return(base)
  base + terra::rast(file.path(stage_dir, "we/change",
                               paste0(sp, "_", climate_short[[cl]], "_", scenario_short[[sc]], ".tif")))
}
ref_current <- baseline_q95 |> filter(climate_id == "current")
index_raster <- function(idx, cl, sc) {
  members <- index_members[[idx]]
  rs <- lapply(members, function(sp) {
    stage_rast(sp, cl, sc) / ref_current$baseline_q95_reference[ref_current$species == sp]
  })
  total <- Reduce(`+`, lapply(rs, function(r) terra::ifel(is.na(r), 0, r)))
  n <- Reduce(`+`, lapply(rs, function(r) terra::ifel(is.na(r), 0, 1)))
  terra::ifel(n > 0, total / n, NA_real_)
}
fin <- function(r) { v <- terra::values(r, mat = FALSE); v[is.finite(v)] }
pc <- function(new, base) if (!is.finite(base) || base == 0) NA_real_ else 100 * (new - base) / base

idx_rows <- list()
for (idx in names(index_members)) for (cl in climate_ids) {
  base_r <- index_raster(idx, cl, "baseline")
  bv <- fin(base_r); bv <- bv[bv >= 0]
  bref <- quantile(bv, 0.95, names = FALSE)
  for (sc in scenario_ids) {
    is_base <- sc == "baseline"
    sr <- if (is_base) base_r else index_raster(idx, cl, sc)
    ch <- if (is_base) NULL else sr - base_r
    template <- old_idx |> filter(index_id == idx, climate_id == cl, scenario_id == sc)
    stopifnot(nrow(template) == 1)
    out_rel <- if (is_base) template$prediction_raster_rel_path else template$absolute_change_raster_rel_path
    out_file <- file.path(stage_dir, "we/indices", basename(out_rel))
    terra::writeRaster(if (is_base) sr else ch, out_file, overwrite = TRUE, datatype = "FLT4S",
                       gdal = c("COMPRESS=DEFLATE", "PREDICTOR=3", "TILED=YES"))
    sv <- fin(sr); cv <- if (is_base) rep(0, length(sv)) else fin(ch)
    row <- template
    row$maximum <- if (is_base) bref else 50
    row$q99_species <- quantile(sv, 0.99, names = FALSE)
    row$display_absolute_change_limit <- if (is_base) 0 else quantile(abs(cv), 0.95, names = FALSE)
    row$maximum_absolute_change <- if (is_base) 0 else max(abs(cv))
    row$baseline_q95_reference <- bref
    row$q95_abs_scaled_change <- if (is_base) 0 else quantile(abs(100 * cv / bref), 0.95, names = FALSE)
    row$mean_prediction <- mean(sv); row$mean_baseline_prediction <- mean(bv)
    row$percent_change_in_total <- pc(sum(sv), sum(bv))
    row$percentage_change_in_mean <- pc(mean(sv), mean(bv))
    row$n_tetrads <- length(sv)
    row$n_tetrads_changed <- if (is_base) 0L else sum(abs(cv) > sqrt(.Machine$double.eps))
    idx_rows[[length(idx_rows) + 1]] <- row
  }
}
new_idx <- bind_rows(idx_rows)
saveRDS(new_idx, file.path(stage_dir, "woodland_bird_index_lookup.rds"))

# Validation: the Shrub-favouring index has no Redstart, so it must reproduce
shr <- new_idx$index_id == "shrub_favouring_bird_index"
num_i <- c("maximum", "q99_species", "display_absolute_change_limit", "maximum_absolute_change",
           "baseline_q95_reference", "q95_abs_scaled_change", "mean_prediction",
           "mean_baseline_prediction", "percent_change_in_total", "percentage_change_in_mean", "n_tetrads")
dif <- map_dbl(num_i, function(cn) {
  a <- old_idx[[cn]][match(paste(new_idx$index_id, new_idx$climate_id, new_idx$scenario_id)[shr],
                           paste(old_idx$index_id, old_idx$climate_id, old_idx$scenario_id))]
  b <- new_idx[[cn]][shr]
  max(abs(a - b), na.rm = TRUE)
})
message("Shrub-favouring index lookup max differences: ", paste(num_i, signif(dif, 3), collapse = "; "))
if (max(dif) > 1e-5) stop("Index method does not reproduce the deployed Shrub-favouring index.")
sh_files <- unique(basename(c(new_idx$prediction_raster_rel_path[shr], na.omit(new_idx$absolute_change_raster_rel_path[shr]))))
sd <- map_dbl(sh_files, function(f) compare_rasters(file.path(stage_dir, "we/indices", f),
                                                     file.path(deploy_dir, "data/rasters/we/indices", f))$max_diff)
message("Shrub index rasters compared: ", length(sh_files), "; max diff ", max(sd))
if (max(sd) > 1e-5) stop("Shrub-favouring index rasters do not match.")

message("\nAll validation checks passed.")

# Summary of what changed
old_cmp <- old_idx |> filter(index_id != "shrub_favouring_bird_index") |>
  select(index_id, climate_id, scenario_id, old = percent_change_in_total)
print(as.data.frame(new_idx |> filter(index_id != "shrub_favouring_bird_index") |>
        select(index_id, climate_id, scenario_id, new = percent_change_in_total) |>
        left_join(old_cmp, by = c("index_id", "climate_id", "scenario_id")) |>
        mutate(across(c(new, old), \(x) round(as.numeric(x), 2)))))

# ------------------------------------------------------------
# Apply
# ------------------------------------------------------------
if (APPLY) {
  backup <- file.path(project_dir, "dj_outputs/app_data_before_Redstart_update")
  if (!dir.exists(backup)) {
    dir.create(backup, recursive = TRUE)
    file.copy(file.path(deploy_dir, "data/lookups"), backup, recursive = TRUE)
    file.copy(file.path(deploy_dir, "data/rasters/we"), backup, recursive = TRUE)
  }
  for (f in list.files(file.path(stage_dir, "we/baseline"), pattern = "^RT_.*tif$", full.names = TRUE))
    file.copy(f, file.path(deploy_dir, "data/rasters/we/baseline", basename(f)), overwrite = TRUE)
  for (f in list.files(file.path(stage_dir, "we/change"), pattern = "^RT_.*tif$", full.names = TRUE))
    file.copy(f, file.path(deploy_dir, "data/rasters/we/change", basename(f)), overwrite = TRUE)
  unlink(file.path(deploy_dir, "data/rasters/we/change", c("RT_current_young_low_canopy.tif", "RT_future_young_low_canopy.tif")))
  affected <- unique(basename(c(new_idx$prediction_raster_rel_path[!shr],
                                na.omit(new_idx$absolute_change_raster_rel_path[!shr]))))
  for (f in affected)
    file.copy(file.path(stage_dir, "we/indices", f), file.path(deploy_dir, "data/rasters/we/indices", f), overwrite = TRUE)
  file.copy(file.path(stage_dir, "management_raster_lookup.rds"),
            file.path(deploy_dir, "data/lookups/management_raster_lookup.rds"), overwrite = TRUE)
  file.copy(file.path(stage_dir, "woodland_bird_index_lookup.rds"),
            file.path(deploy_dir, "data/lookups/woodland_bird_index_lookup.rds"), overwrite = TRUE)
  message("Applied to ", deploy_dir)
} else {
  message("Staged only. Re-run with APPLY_RT_UPDATE=TRUE to copy to the deployment folder.")
}
