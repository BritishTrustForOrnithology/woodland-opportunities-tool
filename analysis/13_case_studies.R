# ============================================================
# 13_case_studies.R
#
# Small point-estimate tables quoted in the Case studies tab and manuscript:
# the same numbers a user would read from the app's maps and tables.
#   1. Willow Warbler by band of northing.
#   2. Scotland: west v east, and overlap with breeding-wader classes.
# Predictions are the saved scenario predictions behind the app rasters
# (dj_outputs/predictions/seven_woodland_scenarios_v2).
# Output: <deployment_folder>/data/case_studies/case_studies.rds
# ============================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(sf)
  library(terra)
})

project_dir <- Sys.getenv("WO_DATA_DIR", "model_data")
deploy_dir <- Sys.getenv("WO_APP_DIR", getwd())
pred_dir <- file.path(project_dir, "dj_outputs/predictions/seven_woodland_scenarios_v2")

split_easting <- 300000
split_northing <- 800000
wader_min_class <- 4L
# Example local authorities. Override with CS_LAS="A,B,C" to try others.
target_las <- if (nzchar(Sys.getenv("CS_LAS"))) {
  strsplit(Sys.getenv("CS_LAS"), ",")[[1]]
} else {
  c("Argyll and Bute", "North Ayrshire", "Perth and Kinross", "Fife", "Scottish Borders", "Angus", "Aberdeenshire", "Na h-Eileanan Siar")
}
scenario_labels <- c(
  broadleaved_expansion = "Broadleaved expansion",
  conifer_expansion = "Conifer expansion",
  scattered_regeneration = "Low-canopy young woodland",
  ancient_type_expansion = "Structurally complex woodland"
)
climate_ids <- c("current", "future_2061_2080")
species_names <- c(
  WW = "Willow Warbler", RT = "Redstart", ST = "Song Thrush",
  WO = "Wood Warbler", SF = "Spotted Flycatcher", BF = "Bullfinch",
  GW = "Garden Warbler", MT = "Mistle Thrush", TP = "Tree Pipit"
)
index_members <- list(
  `Declining woodland bird index` = names(species_names),
  `Shrub-favouring bird index` = c("BF", "WW", "GW", "TP"),
  `Mature woodland bird index` = c("SF", "RT", "MT", "ST", "WO")
)

# ---- predictions ------------------------------------------------
read_pred <- function(cl, sc) {
  readRDS(file.path(pred_dir, paste0("predictions_", cl, "__", sc, ".rds"))) |>
    transmute(
      tetrad_id = as.character(tetrad_id), easting, northing, species,
      prediction, woodland_added_km2
    ) |>
    mutate(climate_id = cl, scenario_id = sc)
}
preds <- bind_rows(lapply(climate_ids, function(cl) {
  bind_rows(lapply(c("baseline", names(scenario_labels)), function(sc) read_pred(cl, sc)))
}))

# Redstart shows no response to low-canopy woodland, so it stays at its baseline
# abundance in that scenario (as in the grouped indices in the app).
baseline_values <- preds |>
  filter(scenario_id == "baseline") |>
  select(tetrad_id, climate_id, species, baseline_value = prediction)
preds <- preds |>
  left_join(baseline_values, by = c("tetrad_id", "climate_id", "species")) |>
  mutate(prediction = if_else(
    species == "RT" & scenario_id == "scattered_regeneration",
    baseline_value, prediction
  )) |>
  select(-baseline_value)

q95 <- preds |>
  filter(climate_id == "current", scenario_id == "baseline") |>
  group_by(species) |>
  summarise(q95 = quantile(prediction, 0.95, na.rm = TRUE), .groups = "drop")

# ---- tetrad attributes ------------------------------------------
tet <- preds |>
  filter(climate_id == "current", scenario_id == "baseline", species == "WW") |>
  distinct(tetrad_id, easting, northing)
pts <- sf::st_transform(
  sf::st_as_sf(tet, coords = c("easting", "northing"), crs = 27700, remove = FALSE),
  3857
)
areas <- readRDS(file.path(deploy_dir, "data/strategic/strategic_areas_extraction_3857.rds"))
areas <- sf::st_make_valid(sf::st_transform(areas, 3857)) |>
  filter(.area_framework == "Scotland Local Authority") |>
  select(la_name = .lnrs_name)
joined <- sf::st_join(pts, areas, join = sf::st_within)
joined <- joined[!duplicated(joined$tetrad_id), ]
tet$la_name <- joined$la_name[match(tet$tetrad_id, joined$tetrad_id)]
tet$is_scotland <- !is.na(tet$la_name)
pv <- terra::vect(pts)
tet$wader_curlew <- as.integer(round(terra::extract(
  terra::rast(file.path(deploy_dir, "data/rasters/waders/curlew_classes.tif")), pv)[[2]]))
tet$wader_all <- as.integer(round(terra::extract(
  terra::rast(file.path(deploy_dir, "data/rasters/waders/all_waders_classes.tif")), pv)[[2]]))
tet$wader_curlew_high <- !is.na(tet$wader_curlew) & tet$wader_curlew >= wader_min_class
tet$west <- tet$easting < split_easting
tet$band <- cut(
  tet$northing, c(-Inf, 200e3, 400e3, 600e3, 800e3, Inf),
  labels = c(
    "Southern England (northing under 200 km)",
    "Midlands and Wales (200\u2013400 km)",
    "Northern England and southern Scotland (400\u2013600 km)",
    "Central Scotland (600\u2013800 km)",
    "Northern Scotland (over 800 km)"
  )
)

# ---- summaries ---------------------------------------------------
# value per unit (species or index) per tetrad x climate x scenario
unit_values <- function(unit) {
  members <- if (unit %in% names(species_names)) unit else index_members[[unit]]
  preds |>
    filter(species %in% members) |>
    left_join(q95, by = "species") |>
    mutate(v = prediction / q95) |>
    group_by(tetrad_id, climate_id, scenario_id) |>
    summarise(v = mean(v), added = first(woodland_added_km2), .groups = "drop")
}

summarise_groups <- function(values, group_col, unit_label) {
  values |>
    inner_join(tet |> select(tetrad_id, grp = all_of(group_col)), by = "tetrad_id") |>
    filter(!is.na(grp)) |>
    group_by(grp, climate_id, scenario_id) |>
    summarise(total = sum(v), added_km2 = sum(added, na.rm = TRUE), n_added = sum(added > 0, na.rm = TRUE), .groups = "drop") |>
    mutate(unit_label = unit_label)
}

# Willow Warbler by band
ww <- summarise_groups(unit_values("WW"), "band", "Willow Warbler")
ww_table <- ww |>
  select(-added_km2, -n_added) |>
  pivot_wider(names_from = c(climate_id, scenario_id), values_from = total) |>
  mutate(
    `Climate change alone (%)` = 100 * (future_2061_2080_baseline - current_baseline) / current_baseline,
    across(
      all_of(paste0("current_", names(scenario_labels))),
      ~ 100 * (.x - current_baseline) / current_baseline,
      .names = "cur_{.col}"
    ),
    across(
      all_of(paste0("future_2061_2080_", names(scenario_labels))),
      ~ 100 * (.x - future_2061_2080_baseline) / future_2061_2080_baseline,
      .names = "fut_{.col}"
    ),
    across(
      all_of(paste0("future_2061_2080_", names(scenario_labels))),
      ~ 100 * (.x - current_baseline) / current_baseline,
      .names = "net_{.col}"
    )
  ) |>
  rename(Band = grp) |>
  select(Band, `Climate change alone (%)`, starts_with("cur_"), starts_with("fut_"), starts_with("net_"))

# Context for the Willow Warbler table: each band's predicted abundance as a
# percentage of the current GB total, for the four situations plotted, and the
# number of tetrads that are eligible for woodland in each band.
ww_national_current <- sum(ww$total[ww$climate_id == "current" & ww$scenario_id == "baseline"])
ww_context <- bind_rows(
  ww |> filter(climate_id == "current", scenario_id == "baseline") |> mutate(situation = "2021–2040, no new woodland"),
  ww |> filter(climate_id == "future_2061_2080", scenario_id == "baseline") |> mutate(situation = "2061–2080, no new woodland"),
  ww |> filter(climate_id == "future_2061_2080", scenario_id == "ancient_type_expansion") |> mutate(situation = "2061–2080 + ancient-type woodland"),
  ww |> filter(climate_id == "future_2061_2080", scenario_id == "scattered_regeneration") |> mutate(situation = "2061–2080 + shrub-stage woodland")
) |>
  transmute(Band = as.character(grp), situation, pct_of_current_total = 100 * total / ww_national_current)
ww_eligible <- ww |>
  filter(climate_id == "current", scenario_id %in% c("ancient_type_expansion", "scattered_regeneration")) |>
  transmute(Band = as.character(grp), scenario_id, n_eligible = n_added) |>
  left_join(tet |> count(Band = band, name = "n_tetrads") |> mutate(Band = as.character(Band)), by = "Band")
ww_table <- ww_table |>
  mutate(Band = as.character(Band)) |>
  left_join(
    ww_context |> filter(situation == "2021–2040, no new woodland") |> select(Band, `Share of current abundance (%)` = pct_of_current_total),
    by = "Band"
  )

# Scotland
scot_units <- names(index_members)
tet$side <- ifelse(tet$is_scotland, ifelse(tet$west, "West", "East"), NA)
tet$side_wader <- ifelse(
  tet$is_scotland,
  paste0(tet$side, ": ", ifelse(tet$wader_curlew_high, "high curlew class", "lower curlew class")),
  NA
)
tet$la <- tet$la_name
# Quadrants: west/east of the 300 km easting line, north/south of 800 km northing
tet$quad <- ifelse(
  tet$is_scotland,
  paste0(ifelse(tet$northing >= split_northing, "North", "South"), "-", ifelse(tet$west, "west", "east")),
  NA
)

scot_side <- bind_rows(lapply(c(scot_units, "Willow Warbler"), function(u) {
  u2 <- if (u == "Willow Warbler") "WW" else u
  bind_rows(
    summarise_groups(unit_values(u2), "side", u),
    summarise_groups(unit_values(u2), "side_wader", u) |> mutate(grp = as.character(grp))
  )
}))
scot_quad <- bind_rows(lapply(scot_units, function(u) {
  summarise_groups(unit_values(u), "quad", u)
}))
la_summary <- bind_rows(lapply(scot_units, function(u) {
  summarise_groups(unit_values(u), "la", u)
})) |> filter(grp %in% target_las)

eff <- function(d) {
  base <- d |> filter(scenario_id == "baseline") |> select(grp, climate_id, unit_label, base = total)
  d |>
    filter(scenario_id != "baseline") |>
    left_join(base, by = c("grp", "climate_id", "unit_label")) |>
    mutate(
      change_pct = 100 * (total - base) / base,
      mean_change_per_eligible_tetrad = if_else(n_added > 0, 100 * (total - base) / n_added, NA_real_),
      scenario_label = unname(scenario_labels[scenario_id])
    )
}
scot_side_eff <- eff(scot_side)
scot_quad_eff <- eff(scot_quad)
la_eff <- eff(la_summary)

side_counts <- tet |>
  filter(is_scotland) |>
  group_by(Side = side) |>
  summarise(
    Tetrads = n(),
    `Curlew class high or very high (%)` = 100 * mean(wader_curlew_high),
    `All-wader class high or very high (%)` = 100 * mean(!is.na(wader_all) & wader_all >= wader_min_class),
    .groups = "drop"
  )
la_wader <- tet |>
  filter(la %in% target_las) |>
  group_by(Area = la) |>
  summarise(
    Tetrads = n(),
    `West share (%)` = 100 * mean(west),
    `Curlew class high or very high (%)` = 100 * mean(wader_curlew_high),
    `All-wader class high or very high (%)` = 100 * mean(!is.na(wader_all) & wader_all >= wader_min_class),
    .groups = "drop"
  ) |>
  mutate(
    Side = case_when(
      `West share (%)` >= 75 ~ "West",
      `West share (%)` <= 25 ~ "East",
      TRUE ~ "Both"
    ),
    # Authorities straddling the split are assigned to the side where most of
    # their tetrads fall or that best represents them (chosen by the authors).
    Side_by_share = Side,
    Side = case_when(
      Area == "Dumfries and Galloway" ~ "West",
      Area == "Perth and Kinross" ~ "East",
      TRUE ~ Side
    )
  )

quad_counts <- tet |>
  filter(is_scotland) |>
  group_by(Quadrant = quad) |>
  summarise(
    Tetrads = n(),
    `Curlew class high or very high (%)` = 100 * mean(wader_curlew_high),
    `All-wader class high or very high (%)` = 100 * mean(!is.na(wader_all) & wader_all >= wader_min_class),
    .groups = "drop"
  )
# Each authority is assigned to the quadrant that holds most of its tetrads.
la_quad <- tet |>
  filter(la %in% target_las) |>
  count(Area = la, Quadrant = quad) |>
  group_by(Area) |>
  mutate(`Quadrant share (%)` = 100 * n / sum(n)) |>
  slice_max(n, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(Area, Quadrant, `Quadrant share (%)`)

out_dir <- if (nzchar(Sys.getenv("CS_OUT"))) Sys.getenv("CS_OUT") else file.path(deploy_dir, "data/case_studies")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
saveRDS(
  list(
    ww_table = ww_table, ww_context = ww_context, ww_eligible = ww_eligible, scot_side = scot_side_eff, scot_la = la_eff,
    side_counts = side_counts, la_wader = la_wader,
    scot_quad = scot_quad_eff, quad_counts = quad_counts, la_quad = la_quad,
    settings = list(
      split_easting = split_easting, split_northing = split_northing, wader_min_class = wader_min_class,
      target_las = target_las
    )
  ),
  file.path(out_dir, "case_studies.rds")
)
print(as.data.frame(ww_table))
print(as.data.frame(side_counts))
print(as.data.frame(scot_side_eff |> filter(climate_id == "current", scenario_id == "broadleaved_expansion", unit_label == "Declining woodland bird index") |> select(grp, change_pct, mean_change_per_eligible_tetrad, n_added, added_km2)))
