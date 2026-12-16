# ============================================================
# 15_example_download_workbook.R
#
# Builds an example of the app's "Select an area" download for the manuscript's
# supplementary material, using the app's own functions and data. The two
# example areas are the local authorities contrasted in the Scotland case study.
# Output: <woodland_opportunities>/supplementary/Supplementary_example_area_results.xlsx
# ============================================================

suppressPackageStartupMessages({
  library(shiny); library(bslib); library(leaflet); library(dplyr); library(sf)
  library(terra); library(purrr); library(tibble); library(tidyr); library(ggplot2)
})

deploy_dir <- Sys.getenv("WO_APP_DIR", getwd())
out_file <- file.path(Sys.getenv("WO_PAPER_DIR", "paper"), "Supplementary_example_area_results.xlsx")
setwd(deploy_dir)
for (f in sort(list.files("R", pattern = "[.]R$", full.names = TRUE))) source(f)

example_areas <- c("Argyll and Bute", "Angus")
combinations <- tidyr::crossing(
  species = c("WW", "WO", "SHRUB_INDEX", "MATURE_INDEX"),
  climate_id = c("current", "future_2061_2080"),
  scenario_id = c("scattered_regeneration", "ancient_type_expansion")
)

area_results <- function(area_name) {
  polygon <- lnrs_sf |> filter(.lnrs_name == area_name) |> slice(1)
  id <- polygon$.lnrs_id[[1]]
  area_km2 <- as.numeric(polygon$.lnrs_area_km2[[1]])
  polygon_3857_vect <- lnrs_sf_3857 |> filter(.lnrs_id == id) |> slice(1) |> terra::vect()

  stats <- purrr::pmap_dfr(combinations, function(species, climate_id, scenario_id) {
    pair <- management_raster_pair(species, climate_id, scenario_id)
    bind_cols(
      tibble(species, climate_id, scenario_id),
      extract_prepared_scenario_stats(
        pair$baseline_raster_path, pair$absolute_change_raster_path,
        polygon_3857_vect, exact = TRUE
      )
    )
  })

  combinations |>
    left_join(
      management_raster_lookup |>
        select(species, species_name, climate_id, climate_label, scenario_id, scenario_label),
      by = c("species", "climate_id", "scenario_id")
    ) |>
    left_join(stats, by = c("species", "climate_id", "scenario_id")) |>
    mutate(
      area_id = id, area_name = area_name, area_km2 = area_km2,
      scenario_type = "Woodland expansion",
      percent_mean_change = if_else(
        is.finite(baseline_mean) & baseline_mean > 0,
        100 * (scenario_mean - baseline_mean) / baseline_mean, NA_real_
      ),
      species_order = match(species, woodland_index_species_order),
      climate_order_index = match(climate_id, management_climate_order),
      scenario_order_index = match(scenario_id, management_scenario_order)
    ) |>
    arrange(is.na(species_order), species_order, species_name,
            climate_order_index, scenario_order_index) |>
    select(area_id, area_name, area_km2, scenario_type, species, species_name,
           climate_id, climate_label, scenario_id, scenario_label,
           n_intersecting_cells, baseline_mean, scenario_mean, percent_mean_change)
}

results <- bind_rows(lapply(example_areas, area_results))
polygons <- lnrs_sf |> filter(.lnrs_name %in% example_areas)
wader <- bind_rows(lapply(seq_len(nrow(polygons)), function(i) {
  extract_wader_class_summary(polygons[i, ]) |>
    mutate(area_name = polygons$.lnrs_name[i], .before = 1)
}))
novelty <- bind_rows(lapply(seq_len(nrow(polygons)), function(i) {
  extract_climate_novelty_summary(polygons[i, ]) |>
    mutate(area_name = polygons$.lnrs_name[i], .before = 1)
}))

writexl::write_xlsx(prepare_results_workbook(results, wader, novelty), out_file)
message("Wrote ", out_file, " (", nrow(results), " prediction rows)")
