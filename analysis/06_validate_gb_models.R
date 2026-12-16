# Table 3: random five-fold cross-validation of the Great Britain models.
suppressPackageStartupMessages({
  library(dplyr); library(readr); library(tibble); library(mgcv)
})
project_dir <- Sys.getenv("WO_DATA_DIR", "model_data")
source("analysis/00_formulas.R")
model_data <- as.data.frame(readRDS(file.path(project_dir, "dj_models/model_diagnostics/gb/model_data.rds")))

results <- bind_rows(lapply(species_lookup$species_code, function(species) {
  formula <- species_formula(species)
  data <- model_data[stats::complete.cases(model_data[, all.vars(formula)]), ]
  scores <- cv_scores(data[[species]], random_cv(formula, data))
  message(species, ": R2 = ", round(scores[["r2"]], 3), ", rho = ", round(scores[["rho"]], 3))
  tibble(species_code = species, cv_r2 = scores[["r2"]], cv_spearman = scores[["rho"]])
}))
results$reliability <- cut(results$cv_spearman, c(-Inf, 0.30, 0.50, Inf),
                           c("Lower", "Moderate", "Higher"), right = FALSE)
write_csv(results, file.path(project_dir, "dj_models/model_diagnostics/gb/table_3_validation.csv"))
print(as.data.frame(results))
