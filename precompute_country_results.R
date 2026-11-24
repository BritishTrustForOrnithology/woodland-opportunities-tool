# Pre-calculate the whole-country (England, Scotland, Wales) results used by the app,
# so the hosted app does not need to extract them live (it runs out of memory).
# Re-run this whenever the rasters, lookups or country outlines change.
wo <- "C:/Users/david.jarrett/OneDrive - British Trust for Ornithology/Documents/woodland_opportunities"
setwd(file.path(wo, "deployment_folder"))
suppressMessages({ for (f in list.files("R", full.names = TRUE)) source(f) })
country_precomputed <- NULL  # make sure everything is calculated, not looked up

countries <- lnrs_sf |> dplyr::filter(.area_framework == "Country")
stopifnot(nrow(countries) == 3)

# Every baseline / change raster pair the app can request.
mgmt <- management_raster_lookup |>
  dplyr::filter(scenario_id != "baseline") |>
  dplyr::distinct(species, climate_id, scenario_id)
pairs <- purrr::pmap_dfr(mgmt, function(species, climate_id, scenario_id) {
  p <- management_raster_pair(species, climate_id, scenario_id)
  tibble::tibble(baseline = p$baseline_raster_path, change = p$absolute_change_raster_path)
})
tow <- tow_raster_lookup |> dplyr::filter(!is.na(absolute_change_raster_path))
pairs_tow <- purrr::pmap_dfr(
  dplyr::distinct(tow, species, scenario_id),
  function(species, scenario_id) {
    p <- tow_raster_pair(species, scenario_id)
    tibble::tibble(baseline = p$baseline_raster_path, change = p$absolute_change_raster_path)
  }
)
# Baseline-only rasters (no change layer), in case the app asks for them.
baselines <- tibble::tibble(
  baseline = unique(c(management_raster_lookup$raster_path[management_raster_lookup$scenario_id == "baseline"],
                      tow_raster_lookup$raster_path)),
  change = NA_character_
)
baselines <- dplyr::filter(baselines, file.exists(baseline))
pairs <- dplyr::distinct(dplyr::bind_rows(pairs, pairs_tow, baselines))
cat("raster pairs:", nrow(pairs), " x 3 countries\n")

scenario_stats <- list(); wader <- list(); novelty <- list()
for (i in seq_len(nrow(countries))) {
  ctry <- countries[i, ]
  id <- as.integer(ctry$.lnrs_id)
  pv <- terra::vect(lnrs_sf_3857[lnrs_sf_3857$.lnrs_id == ctry$.lnrs_id, ])
  cat(ctry$.lnrs_name, "- wader and novelty\n")
  wader[[as.character(id)]] <- extract_wader_class_summary(ctry)
  novelty[[as.character(id)]] <- extract_climate_novelty_summary(ctry)
  for (j in seq_len(nrow(pairs))) {
    s <- extract_prepared_scenario_stats(pairs$baseline[j], pairs$change[j], pv, exact = TRUE)
    scenario_stats[[length(scenario_stats) + 1L]] <- dplyr::bind_cols(
      tibble::tibble(area_id = id,
                     baseline_key = precomputed_path_key(pairs$baseline[j]),
                     change_key = precomputed_path_key(pairs$change[j])), s)
    if (j %% 20 == 0) cat("  ", ctry$.lnrs_name, j, "/", nrow(pairs), "\n")
  }
}
out <- list(
  scenario_stats = dplyr::bind_rows(scenario_stats),
  wader = wader, novelty = novelty,
  created = Sys.time()
)
saveRDS(out, file.path("data", "strategic", "country_precomputed.rds"))
cat("saved", nrow(out$scenario_stats), "rows;",
    round(file.size(file.path("data", "strategic", "country_precomputed.rds")) / 1024), "KB\n")
