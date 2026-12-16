# Final model formulas, shared by the fitting and validation scripts.
# Smooths use thin-plate shrinkage splines (bs = "ts"); k = 5 unless listed.

species_lookup <- tibble::tribble(
  ~species_code, ~species_name,
  "BF", "Bullfinch", "GW", "Garden Warbler", "MT", "Mistle Thrush",
  "RT", "Redstart", "SF", "Spotted Flycatcher", "ST", "Song Thrush",
  "TP", "Tree Pipit", "WO", "Wood Warbler", "WW", "Willow Warbler"
)

smooth_predictors <- c(
  "temp_21", "precip_21", "heterogeneity", "elevation", "slope", "Road",
  "Arable", "IG", "Neut_G", "Calc_G", "Acid_G", "Fen_Marsh_Swamp", "Heather",
  "Heather_grassland", "Bog", "Inland_Rock", "Saltwater", "Freshwater",
  "SL_Rock", "SL_Sed", "Litt_Rock", "Litt_Sed", "Saltmarsh", "Urban",
  "Suburban", "Broadleaved", "Conifer", "lowmixdecid", "uplbirch", "uplash",
  "uploak", "otherbroad", "pine", "otherconif", "othermix", "ancient_wood",
  "young_low_canopy_ha", "woodland_patch_size", "canopy_roughness"
)

species_formula <- function(species) {
  predictors <- smooth_predictors
  if (species == "MT") predictors <- setdiff(predictors, "canopy_roughness")
  k <- setNames(rep(5, length(predictors)), predictors)
  k[intersect(c("young_low_canopy_ha", "woodland_patch_size"), predictors)] <- 6
  k[intersect("canopy_roughness", predictors)] <- 10
  if (species == "WO") k[c("temp_21", "precip_21", "Conifer", "ancient_wood")] <- 8
  terms <- sprintf('s(%s, k = %d, bs = "ts")', predictors, k)
  stats::as.formula(paste(species, "~ lowbeechyew +", paste(terms, collapse = " + ")))
}

fit_gam <- function(formula, data) {
  mgcv::bam(formula, data = data, family = mgcv::nb(), method = "fREML",
            discrete = TRUE, nthreads = max(1, parallel::detectCores(FALSE) - 1, na.rm = TRUE))
}

cv_scores <- function(observed, predicted) {
  c(r2 = 1 - sum((observed - predicted)^2) / sum((observed - mean(observed))^2),
    rho = stats::cor(observed, predicted, method = "spearman"))
}

# Subsets of the data (England, or a training fold) can leave a predictor with
# very few distinct values. Constant predictors are dropped, two-valued ones
# enter as linear terms and k is capped at the number of distinct values.
adapt_formula <- function(formula, data) {
  terms <- vapply(attr(stats::terms(formula), "term.labels"), function(term) {
    if (!startsWith(term, "s(")) return(term)
    call <- str2lang(term)
    variable <- as.character(call[[2]])
    n <- length(unique(data[[variable]]))
    if (n == 1) return(NA_character_)
    if (n == 2) return(variable)
    call$k <- min(call$k, n)
    paste(deparse(call, width.cutoff = 500), collapse = "")
  }, character(1))
  stats::reformulate(stats::na.omit(terms), response = all.vars(formula)[1])
}

# Random five-fold cross-validation: pooled out-of-fold predictions
random_cv <- function(formula, data, seed = 1) {
  set.seed(seed)
  fold <- sample(rep(1:5, length.out = nrow(data)))
  predicted <- numeric(nrow(data))
  for (k in 1:5) {
    train <- data[fold != k, ]
    model <- fit_gam(adapt_formula(formula, train), train)
    predicted[fold == k] <- as.numeric(predict(model, data[fold == k, ], type = "response"))
  }
  predicted
}
