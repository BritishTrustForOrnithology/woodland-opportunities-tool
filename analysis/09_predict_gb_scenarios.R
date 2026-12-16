# Predict the baseline and four woodland expansion scenarios for each species
# under both climate periods, and calculate change from the same-climate baseline.
suppressPackageStartupMessages({
  library(dplyr); library(readr); library(tibble); library(mgcv)
})
project_dir <- Sys.getenv("WO_DATA_DIR", "model_data")
source("analysis/00_formulas.R")
model_dir <- file.path(project_dir, "dj_models/fitted_gam_models_no_coords")
scenario_dir <- file.path(project_dir, "dj_data/scenario_inputs/seven_woodland_scenarios")
output_dir <- file.path(project_dir, "dj_outputs/predictions/seven_woodland_scenarios_v2")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

scenario_labels <- c(baseline = "Baseline",
  broadleaved_expansion = "Broadleaved expansion", conifer_expansion = "Conifer expansion",
  scattered_regeneration = "Scattered regeneration woodland",
  ancient_type_expansion = "Ancient-type broadleaved expansion")
climate_labels <- c(current = "Current climate", future_2061_2080 = "2061-2080 climate")
extra <- c("woodland_added_km2", "low_canopy_added_ha", "new_patch_count",
           "new_patch_target_size_ha", "tri_increment_applied", "ancient_type_added_km2")

for (climate in names(climate_labels)) {
  baseline <- NULL
  for (scenario in names(scenario_labels)) {
    inputs <- as.data.frame(readRDS(file.path(scenario_dir, paste0("predictors_", scenario, ".rds"))))
    inputs$geometry <- NULL
    for (alias in c(young_low_canopy_ha = "areahtless5m", woodland_patch_size = "patchareamean",
                    canopy_roughness = "tri") |> names()) {
      source_name <- c(young_low_canopy_ha = "areahtless5m", woodland_patch_size = "patchareamean",
                       canopy_roughness = "tri")[[alias]]
      if (!alias %in% names(inputs)) inputs[[alias]] <- as.numeric(inputs[[source_name]])
    }
    if (climate == "future_2061_2080") {
      inputs$temp_21 <- inputs$temp_61
      inputs$precip_21 <- inputs$precip_61
    }
    predictions <- bind_rows(lapply(species_lookup$species_code, function(species) {
      model <- readRDS(file.path(model_dir, paste0("GAM_", species, "_no_coords.rds")))
      out <- inputs[, intersect(c("tetrad_id", "easting", "northing", extra), names(inputs))]
      out$species <- species
      out$species_name <- species_lookup$species_name[species_lookup$species_code == species]
      newdata <- inputs
      # Keep patch size within the range the model was fitted to
      limits <- range(model$model$woodland_patch_size, na.rm = TRUE)
      newdata$woodland_patch_size <- pmin(pmax(newdata$woodland_patch_size, limits[1]), limits[2])
      complete <- stats::complete.cases(newdata[, all.vars(formula(model))[-1]])
      out$prediction <- NA_real_
      out$prediction[complete] <- as.numeric(predict(model, newdata[complete, ], type = "response"))
      out
    })) |>
      mutate(climate_id = climate, climate_label = climate_labels[[climate]],
             scenario_id = scenario, scenario_label = scenario_labels[[scenario]])
    if (scenario == "baseline") baseline <- predictions$prediction
    predictions <- predictions |>
      mutate(baseline_prediction = baseline,
             absolute_change = prediction - baseline_prediction,
             percent_change = if_else(baseline_prediction > 0,
                                      100 * absolute_change / baseline_prediction, NA_real_))
    saveRDS(predictions, file.path(output_dir, paste0("predictions_", climate, "__", scenario, ".rds")))
    message("Saved ", climate, " / ", scenario)
  }
}
