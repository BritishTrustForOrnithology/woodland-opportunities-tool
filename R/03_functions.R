# R/03_functions.R
# Loaded automatically by Shiny (files in R/ run in alphabetical order
# before app.R). Map-layer builders, raster and area calculations, and shared help text.

# ----------------------------
# 5b. Five retained woodland-scenario rasters
# ----------------------------

management_raster_lookup_path <- file.path(
  lookup_dir,
  "management_raster_lookup.rds"
)

if (!file.exists(management_raster_lookup_path)) {
  stop(
    "Cannot find management-scenario raster lookup: ",
    management_raster_lookup_path,
    "\nThe deployment package is incomplete."
  )
}

management_raster_lookup <- readRDS(
  management_raster_lookup_path
)

management_supported_species <- c(
  "BF", "SF", "RT", "MT", "ST", "WO", "WW", "GW", "TP"
)

management_lookup_required_cols <- c(
  "species",
  "species_name",
  "climate_id",
  "climate_label",
  "scenario_id",
  "scenario_label",
  "q99_species",
  "raster_rel_path",
  "mean_prediction",
  "mean_baseline_prediction",
  "percent_change_in_total",
  "n_tetrads",
  "display_absolute_change_limit",
  "maximum_absolute_change",
  "baseline_q95_reference",
  "q95_abs_scaled_change",
  "absolute_change_raster_rel_path"
)

management_lookup_missing_cols <- setdiff(
  management_lookup_required_cols,
  names(management_raster_lookup)
)

if (length(management_lookup_missing_cols) > 0) {
  stop(
    "Management raster lookup is missing required columns: ",
    paste(management_lookup_missing_cols, collapse = ", "),
    "\nLookup opened: ", management_raster_lookup_path
  )
}

management_raster_lookup <- management_raster_lookup |>
  mutate(
    q99_species = as.numeric(q99_species),
    display_absolute_change_limit =
      as.numeric(display_absolute_change_limit),
    maximum_absolute_change = as.numeric(maximum_absolute_change),
    baseline_q95_reference = as.numeric(baseline_q95_reference),
    q95_abs_scaled_change = as.numeric(q95_abs_scaled_change),
    mean_prediction = as.numeric(mean_prediction),
    mean_baseline_prediction =
      as.numeric(mean_baseline_prediction),
    percent_change_in_total =
      as.numeric(percent_change_in_total),
    raster_path = normalizePath(
      file.path(project_dir, raster_rel_path),
      winslash = "/",
      mustWork = FALSE
    ),
    absolute_change_raster_path = if_else(
      is.na(absolute_change_raster_rel_path) |
        absolute_change_raster_rel_path == "",
      NA_character_,
      normalizePath(
        file.path(project_dir, absolute_change_raster_rel_path),
        winslash = "/",
        mustWork = FALSE
      )
    )
  ) |>
  filter(
    species %in% management_supported_species
  )

management_index_rows <- woodland_index_lookup |>
  filter(source_type == "management") |>
  transmute(
    species,
    species_name,
    climate_id,
    climate_label,
    scenario_id,
    scenario_label,
    q99_species = as.numeric(q99_species),
    raster_rel_path = prediction_raster_rel_path,
    mean_prediction = as.numeric(mean_prediction),
    mean_baseline_prediction = as.numeric(mean_baseline_prediction),
    percent_change_in_total = as.numeric(percent_change_in_total),
    n_tetrads = as.numeric(n_tetrads),
    display_absolute_change_limit =
      as.numeric(display_absolute_change_limit),
    maximum_absolute_change = as.numeric(maximum_absolute_change),
    baseline_q95_reference = as.numeric(baseline_q95_reference),
    q95_abs_scaled_change = as.numeric(q95_abs_scaled_change),
    absolute_change_raster_rel_path,
    raster_path = prediction_raster_path,
    absolute_change_raster_path
  )

management_raster_lookup <- bind_rows(
  management_raster_lookup,
  management_index_rows
)

management_expected_species <- c(
  management_supported_species,
  woodland_index_species_order
)
management_lookup_coverage <- management_raster_lookup |>
  count(species, climate_id, scenario_id, name = "n_rows")

# Redstart shows no response to low-canopy woodland, so it has no prediction
# for that scenario. Its value is held at baseline in the grouped indices.
management_unavailable_combinations <- tibble::tibble(
  species = "RT",
  scenario_id = "scattered_regeneration"
)

management_combination_available <- function(species, scenario_id) {
  !paste(species, scenario_id) %in% paste(
    management_unavailable_combinations$species,
    management_unavailable_combinations$scenario_id
  )
}

management_unavailable_message <- paste0(
  "Redstart shows no response to low-canopy woodland, so it is not ",
  "predicted for that scenario."
)

if (
  nrow(management_lookup_coverage) !=
    length(management_expected_species) * 2L * 5L -
      2L * nrow(management_unavailable_combinations) ||
    any(management_lookup_coverage$n_rows != 1L) ||
    !setequal(management_lookup_coverage$species, management_expected_species) ||
    !setequal(
      management_lookup_coverage$climate_id,
      c("current", "future_2061_2080")
    ) ||
    !setequal(
      management_lookup_coverage$scenario_id,
      c(
        "baseline", "broadleaved_expansion", "conifer_expansion",
        "scattered_regeneration", "ancient_type_expansion"
      )
    )
) {
  stop(
    "The Woodland Expansion lookups must contain exactly one row for every ",
    "supported species/index, climate period and scenario."
  )
}

baseline_management_raster_paths <- management_raster_lookup |>
  filter(scenario_id == "baseline") |>
  pull(raster_path) |>
  unique()

missing_management_rasters <- baseline_management_raster_paths[
  is.na(baseline_management_raster_paths) |
    !file.exists(baseline_management_raster_paths)
]

if (length(missing_management_rasters) > 0) {
  stop(
    "Some management-scenario rasters are missing:\n",
    paste(missing_management_rasters, collapse = "\n")
  )
}

all_management_absolute_change_rasters <- management_raster_lookup |>
  filter(scenario_id != "baseline") |>
  pull(absolute_change_raster_path) |>
  unique()

missing_management_absolute_change_rasters <-
  all_management_absolute_change_rasters[
    is.na(all_management_absolute_change_rasters) |
      !file.exists(all_management_absolute_change_rasters)
  ]

if (length(missing_management_absolute_change_rasters) > 0) {
  stop(
    "Some Woodland Expansion absolute-change rasters are missing from the ",
    "deployment package."
  )
}

# Each raster is displayed as absolute change divided by that species and
# climate's 95th-percentile baseline abundance. Every map uses the same fixed
# scale from -50% to +50%. Values outside that range retain their true value
# in the data but are clamped to the darkest map colour.
universal_scaled_change_limit <- 50

# Every change map divides by its baseline 95th-percentile abundance, so each
# reference must be a positive number.
invalid_q95_references <- c(
  management = sum(!(
    is.finite(management_raster_lookup$baseline_q95_reference) &
      management_raster_lookup$baseline_q95_reference > 0
  )),
  trees_outside_woodland = sum(!(
    is.finite(tow_raster_lookup$baseline_q95_reference) &
      tow_raster_lookup$baseline_q95_reference > 0
  )),
  woodland_bird_index = sum(!(
    is.finite(as.numeric(woodland_index_lookup$baseline_q95_reference)) &
      as.numeric(woodland_index_lookup$baseline_q95_reference) > 0
  ))
)

if (any(invalid_q95_references > 0)) {
  stop(
    "Lookups contain missing or non-positive baseline_q95_reference values: ",
    paste(
      names(invalid_q95_references), invalid_q95_references,
      sep = " = ", collapse = "; "
    )
  )
}

validate_raster_manifest <- function(paths, collection_name) {
  paths <- unique(paths)

  if (length(paths) == 0) {
    stop(collection_name, " contains no raster files.")
  }

  empty_files <- paths[
    is.na(file.info(paths)$size) |
      file.info(paths)$size <= 0
  ]

  if (length(empty_files) > 0) {
    stop(
      collection_name,
      " contains empty or unreadable files:\n",
      paste(empty_files, collapse = "\n")
    )
  }

  # Opening every raster here substantially slows cold starts, so the app
  # checks the manifest and opens a single representative file.
  representative <- paths[[1]]
  representative_ok <- tryCatch(
    {
      raster <- terra::rast(representative)
      terra::nlyr(raster) > 0 && terra::ncell(raster) > 0
    },
    error = function(error) FALSE
  )

  if (!representative_ok) {
    stop(
      collection_name,
      " contains an unreadable representative raster: ",
      representative
    )
  }

  message(
    "Startup validation passed: ",
    collection_name,
    " (",
    length(paths),
    " raster files)."
  )
}

validate_raster_manifest(
  baseline_tow_raster_paths,
  "Trees Outside Woodland baseline abundance rasters"
)
validate_raster_manifest(
  baseline_management_raster_paths,
  "Woodland Expansion baseline abundance rasters"
)
validate_raster_manifest(
  tow_raster_lookup$absolute_change_raster_path[
    !is.na(tow_raster_lookup$absolute_change_raster_path)
  ],
  "Trees Outside Woodland absolute-change rasters"
)
validate_raster_manifest(
  management_raster_lookup$absolute_change_raster_path[
    !is.na(management_raster_lookup$absolute_change_raster_path)
  ],
  "Woodland Expansion absolute-change rasters"
)
management_species_choices_tbl <- management_raster_lookup |>
  distinct(species, species_name) |>
  mutate(
    index_order = match(species, woodland_index_species_order)
  ) |>
  arrange(is.na(index_order), index_order, species_name) |>
  select(-index_order)

management_species_choices_named <- setNames(
  management_species_choices_tbl$species,
  management_species_choices_tbl$species_name
)

# The Climate baselines page uses the same species and grouped indices as the
# Woodland expansion page.
climate_species_choices_tbl <- management_species_choices_tbl

climate_species_choices_named <- setNames(
  climate_species_choices_tbl$species,
  climate_species_choices_tbl$species_name
)

management_climate_order <- c(
  "current",
  "future_2061_2080"
)

management_climate_choices_tbl <- management_raster_lookup |>
  distinct(climate_id, climate_label) |>
  mutate(
    climate_order = match(
      climate_id,
      management_climate_order
    )
  ) |>
  arrange(climate_order)

management_climate_choices_named <- setNames(
  management_climate_choices_tbl$climate_id,
  management_climate_choices_tbl$climate_label
)

management_scenario_order <- c(
  "baseline",
  "broadleaved_expansion",
  "conifer_expansion",
  "scattered_regeneration",
  "ancient_type_expansion"
)

missing_management_scenarios <- setdiff(
  management_scenario_order,
  unique(management_raster_lookup$scenario_id)
)

if (length(missing_management_scenarios) > 0) {
  stop(
    "management_raster_lookup.rds does not contain all five retained ",
    "woodland scenarios.\nMissing: ",
    paste(missing_management_scenarios, collapse = ", ")
  )
}

management_scenario_choices_tbl <- management_raster_lookup |>
  distinct(scenario_id, scenario_label) |>
  filter(scenario_id %in% management_scenario_order) |>
  mutate(
    scenario_order = match(
      scenario_id,
      management_scenario_order
    )
  ) |>
  arrange(scenario_order)

management_scenario_choices_named <- setNames(
  management_scenario_choices_tbl$scenario_id,
  management_scenario_choices_tbl$scenario_label
)

management_map_scenario_choices_tbl <- management_scenario_choices_tbl |>
  filter(scenario_id != "baseline")

management_map_scenario_choices_named <- setNames(
  management_map_scenario_choices_tbl$scenario_id,
  management_map_scenario_choices_tbl$scenario_label
)

management_palette <- c(
  "#2166ac",
  "#67a9cf",
  "#d1e5f0",
  "#f7f7f7",
  "#fddbc7",
  "#ef8a62",
  "#b2182b"
)

make_management_prediction_layer <- function(
  species_code,
  climate_period,
  scenario
) {
  lookup_row <- management_raster_lookup |>
    filter(
      species == species_code,
      climate_id == climate_period,
      scenario_id == scenario
    ) |>
    slice(1)

  if (nrow(lookup_row) != 1) {
    stop(
      "No unique management raster for ",
      species_code, " / ", climate_period, " / ", scenario
    )
  }

  display_limit <- universal_scaled_change_limit
  baseline_reference <- lookup_row$baseline_q95_reference[[1]]

  list(
    raster = 100 * terra::rast(
      lookup_row$absolute_change_raster_path[[1]]
    ) / baseline_reference,
    palette = local({
      display_limit_value <- display_limit
      base_palette <- leaflet::colorNumeric(
        palette = management_palette,
        domain = c(-display_limit, display_limit),
        na.color = "transparent"
      )

      clamped_palette <- function(values) {
        base_palette(
          emphasise_scaled_change(
            values,
            display_limit_value
          )
        )
      }

      # addLegend() relies on metadata attached to Leaflet palette functions.
      # Preserve it when wrapping the palette to clamp map colours at q99.
      attributes(clamped_palette) <- attributes(base_palette)
      clamped_palette
    }),
    display_limit = display_limit,
    summary = lookup_row
  )
}

# Random five-fold cross-validation results for the final species models (manuscript
# Table 2). The reliability bands are a plain-language reading of the rank
# correlation between observed and predicted abundance in withheld regions.
model_cv_performance <- tibble::tribble(
  ~species, ~young_low_canopy, ~patch_size, ~canopy_roughness, ~cv_r2, ~cv_spearman,
  "BF", TRUE, TRUE, TRUE, 0.08, 0.37,
  "GW", TRUE, TRUE, TRUE, 0.11, 0.37,
  "MT", TRUE, TRUE, FALSE, 0.12, 0.34,
  "RT", TRUE, TRUE, TRUE, 0.25, 0.40,
  "ST", TRUE, TRUE, TRUE, 0.17, 0.48,
  "SF", TRUE, TRUE, TRUE, 0.06, 0.26,
  "TP", TRUE, TRUE, TRUE, 0.12, 0.37,
  "WW", TRUE, TRUE, TRUE, 0.28, 0.65,
  "WO", TRUE, TRUE, TRUE, 0.08, 0.22
) |>
  mutate(
    reliability = case_when(
      cv_spearman >= 0.5 ~ "Higher",
      cv_spearman >= 0.3 ~ "Moderate",
      TRUE ~ "Lower"
    )
  )

# Model diagnostics for the Uncertainty tab (manuscript Table 2), with the
# reliability rating shown as the same coloured pill used on the maps. Returns
# an HTML-ready data frame (render with sanitize.text.function = identity).
model_diagnostics_display <- function() {
  names_by_code <- stats::setNames(
    names(climate_species_choices_named), unname(climate_species_choices_named)
  )
  data.frame(
    Species = names_by_code[model_cv_performance$species],
    `Variation explained (R²)` = formatC(
      model_cv_performance$cv_r2, format = "f", digits = 2
    ),
    `Rank correlation` = formatC(
      model_cv_performance$cv_spearman, format = "f", digits = 2
    ),
    `Reliability rating` = sub(
      "Model reliability: ", "",
      vapply(model_cv_performance$species, reliability_badge, character(1)),
      fixed = TRUE
    ),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

# Diagnostics for the England models behind the trees outside woodland maps
# (manuscript Table 5, models with the predictor).
tow_diagnostics_display <- function() {
  scores <- tibble::tribble(
    ~species, ~name, ~r2, ~rho,
    "BF", "Bullfinch", 0.06, 0.31,
    "RT", "Redstart", 0.20, 0.37,
    "ST", "Song Thrush", 0.14, 0.38,
    "TP", "Tree Pipit", 0.03, 0.30
  )
  number <- function(x) formatC(x, format = "f", digits = 2)
  data.frame(
    Species = scores$name,
    `Variation explained (R²)` = number(scores$r2),
    `Rank correlation` = number(scores$rho),
    `Reliability rating` = sub(
      "Model reliability: ", "",
      vapply(scores$species, reliability_badge, character(1), tow = TRUE),
      fixed = TRUE
    ),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

woodland_index_species_members <- list(
  COMPOSITE = c("BF", "SF", "RT", "MT", "ST", "WO", "WW", "GW", "TP"),
  SHRUB_INDEX = c("BF", "WW", "GW", "TP"),
  MATURE_INDEX = c("SF", "RT", "MT", "ST", "WO")
)

# Partner logo linked to the organisation's site; falls back to the linked name
# when no logo file is in www/partners/.
partner_logo <- function(name, url, file, label = FALSE) {
  has_logo <- file.exists(file.path(project_dir, "www", "partners", file))
  tags$a(
    href = url, target = "_blank", rel = "noopener", title = name,
    class = "partner-logo",
    if (has_logo) {
      tagList(
        tags$img(src = file.path("partners", file), alt = name),
        if (label) tags$span(class = "partner-label", name)
      )
    } else {
      name
    }
  )
}

reliability_badge_colours <- c(
  Higher = "#2e7d32", Moderate = "#b26a00", Lower = "#8a3b3b", Mixed = "#5f6b76"
)

# Small coloured pill (HTML string) giving the model's cross-validation
# reliability; "Mixed" for the grouped indices.
# Trees outside woodland maps come from separate England models, so they carry
# their own ratings (manuscript Table 5; same bands on Spearman's rho).
tow_model_reliability <- c(
  BF = "Moderate", RT = "Moderate", ST = "Moderate", TP = "Moderate"
)

model_reliability_level <- function(species_code, tow = FALSE) {
  level <- if (tow) {
    unname(tow_model_reliability[species_code[species_code %in% names(tow_model_reliability)]])
  } else if (species_code %in% names(woodland_index_species_members)) {
    "Mixed"
  } else {
    model_cv_performance$reliability[model_cv_performance$species == species_code]
  }
  if (length(level) != 1) NA_character_ else level
}

reliability_badge <- function(species_code, warn = FALSE, tow = FALSE) {
  level <- model_reliability_level(species_code, tow)
  if (is.na(level)) return("")

  paste0(
    "<span style='display:inline-block;padding:1px 8px;border-radius:10px;",
    "font-size:11px;font-weight:600;color:#fff;background:",
    reliability_badge_colours[[level]], ";'>Model reliability: ", level,
    if (warn && identical(level, "Lower")) " – treat as exploratory",
    "</span>"
  )
}

# Adds the reliability pill as its own control in the bottom-left corner,
# away from the legend. Does nothing when there is no species code.
add_reliability_badge <- function(map, species_code, tow = FALSE) {
  if (is.null(species_code) || length(species_code) != 1) return(map)
  badge <- reliability_badge(species_code, warn = TRUE, tow = tow)
  if (!nzchar(badge)) return(map)
  leaflet::addControl(
    map,
    html = badge,
    position = "bottomleft",
    className = "info legend reliability-control"
  )
}

model_reliability_note <- function(species_code, tow = FALSE) {
  if (tow) {
    return(tags$p(
      class = "form-text",
      style = "font-size:0.95rem;",
      HTML(reliability_badge(species_code, tow = TRUE)),
      " Rating for the England model used on this map."
    ))
  }
  if (species_code %in% names(woodland_index_species_members)) {
    members <- woodland_index_species_members[[species_code]]
    lower <- model_cv_performance |>
      filter(species %in% members, reliability == "Lower") |>
      pull(species)

    return(tags$p(
      class = "form-text",
      HTML(reliability_badge(species_code)), " This index combines ",
      length(members), " species whose models differ ",
      "in how well they predict unsurveyed places.",
      if (length(lower) > 0) {
        paste0(
          " ", paste(species_name_lookup[lower], collapse = ", "),
          if (length(lower) == 1) " has" else " have",
          " lower reliability."
        )
      }
    ))
  }

  row <- model_cv_performance |> filter(species == species_code)
  if (nrow(row) != 1) return(NULL)

  tags$p(
    class = "form-text",
    style = "font-size:0.95rem;",
    HTML(reliability_badge(species_code)),
    " See the Uncertainty tab."
  )
}

climate_novelty_colours <- c("#8B0000", "#E34A33", "#FEC44F", "#A1D99B", "#238443")
climate_novelty_labels <- c(
  "None (novel climate)", "1–9 tetrads", "10–99", "100–499", "500 or more"
)

# Species-independent: how many 2021-2040 tetrads share each tetrad's projected
# 2061-2080 March-July temperature and rainfall (script 35). Raster values are
# log10(1 + count).
make_climate_novelty_layer <- function() {
  path <- file.path(
    project_dir, "data", "rasters", "climate", "climate_novelty.tif"
  )
  if (!file.exists(path)) stop("Missing climate novelty raster: ", path)

  list(
    raster = terra::rast(path),
    palette = leaflet::colorBin(
      palette = climate_novelty_colours,
      domain = c(0, 4),
      bins = c(0, log10(c(2, 11, 101, 501)), 4),
      na.color = "transparent"
    ),
    legend_title = paste0(
      "2021–2040 tetrads with a similar climate<br>to the projected ",
      "2061–2080 climate"
    ),
    legend_mode = "climate_novelty",
    species_name = "All species",
    map_label = "Climate novelty"
  )
}

make_climate_baseline_layer <- function(species_code, map_type) {
  if (identical(map_type, "climate_novelty")) return(make_climate_novelty_layer())

  current_row <- management_raster_lookup |>
    filter(
      species == .env$species_code,
      climate_id == "current",
      scenario_id == "baseline"
    ) |>
    slice(1)

  future_row <- management_raster_lookup |>
    filter(
      species == .env$species_code,
      climate_id == "future_2061_2080",
      scenario_id == "baseline"
    ) |>
    slice(1)

  if (nrow(current_row) != 1 || nrow(future_row) != 1) {
    stop("Cannot resolve current and future baseline rasters for ", species_code)
  }

  current_raster <- terra::rast(current_row$raster_path[[1]])
  future_raster <- terra::rast(future_row$raster_path[[1]])

  if (!isTRUE(terra::compareGeom(
    current_raster,
    future_raster,
    stopOnError = FALSE
  ))) {
    stop(
      "Current- and future-climate baseline rasters are not aligned. ",
      "The deployment data are inconsistent."
    )
  }

  baseline_reference <- current_row$baseline_q95_reference[[1]]

  if (map_type %in% c("current", "future_2061_2080")) {
    selected_row <- if (map_type == "current") current_row else future_row
    selected_raster <- if (map_type == "current") current_raster else future_raster
    # Use a shared robust scale for both climate periods. The 99th percentile
    # left strongly skewed species such as Mistle Thrush looking washed out.
    abundance_limit <- max(
      current_row$baseline_q95_reference[[1]],
      future_row$baseline_q95_reference[[1]]
    )
    base_abundance_palette <- leaflet::colorNumeric(
      palette = c(
        "#f7f7f7",
        "#dadaeb",
        "#bcbddc",
        "#9e9ac8",
        "#807dba",
        "#6a51a3",
        "#3f007d"
      ),
      domain = c(0, abundance_limit),
      na.color = "transparent"
    )

    # Predictions above the species-specific robust display limit are valid,
    # high-abundance values. Clamp their map colour to the darkest shade rather
    # than allowing the palette function to return transparent cells.
    abundance_palette <- function(values) {
      base_abundance_palette(
        pmin(pmax(values, 0), abundance_limit)
      )
    }
    attributes(abundance_palette) <- attributes(base_abundance_palette)
    return(list(
      raster = selected_raster,
      palette = abundance_palette,
      legend_values = c(0, abundance_limit),
      legend_title = "Relative Abundance",
      reliability_code = species_code,
      legend_mode = "relative_abundance",
      species_name = selected_row$species_name[[1]],
      map_label = if (map_type == "current") "Current climate" else "2061–2080 climate",
      current_mean = current_row$mean_prediction[[1]],
      future_mean = future_row$mean_prediction[[1]],
      n_tetrads = min(current_row$n_tetrads[[1]], future_row$n_tetrads[[1]])
    ))
  }

  display_limit <- universal_scaled_change_limit

  list(
    raster = 100 * (future_raster - current_raster) / baseline_reference,
    palette = local({
      display_limit_value <- display_limit
      base_palette <- leaflet::colorNumeric(
        palette = management_palette,
        domain = c(-display_limit, display_limit),
        na.color = "transparent"
      )

      clamped_palette <- function(values) {
        base_palette(
          emphasise_scaled_change(
            values,
            display_limit_value
          )
        )
      }

      attributes(clamped_palette) <- attributes(base_palette)
      clamped_palette
    }),
    legend_values = c(-display_limit, display_limit),
    legend_title = "Change relative to typical high abundance (%)",
    reliability_code = species_code,
    legend_mode = "numeric_change",
    species_name = current_row$species_name[[1]],
    map_label = "Relative change",
    current_mean = current_row$mean_prediction[[1]],
    future_mean = future_row$mean_prediction[[1]],
    n_tetrads = min(
      current_row$n_tetrads[[1]],
      future_row$n_tetrads[[1]]
    )
  )
}

# Map legends list the highest value at the top. leaflet draws a numeric legend
# from the lowest value down, so the palette and the labels are mirrored about
# the middle of the value range for the legend only (the map is unchanged).
legend_pal_high_first <- function(pal, values) {
  total <- sum(range(values, na.rm = TRUE))
  flipped <- function(x) pal(total - x)
  attributes(flipped) <- attributes(pal)
  flipped
}

legend_labels_high_first <- function(values) {
  total <- sum(range(values, na.rm = TRUE))
  leaflet::labelFormat(transform = function(x) total - x)
}

# Break a long legend title so that the legend takes up less of the map.
# Leaflet renders the title as HTML.
wrap_legend_title <- function(title) {
  if (grepl("<br", title, fixed = TRUE)) return(title)
  width <- max(24, ceiling(nchar(title) / 2) + 3)
  paste(strwrap(title, width = width), collapse = "<br>")
}

add_climate_baseline_legend <- function(map, layer, opacity) {
  if (identical(layer$legend_mode, "wader_index")) {
    return(
      map |>
        addLegend(
          position = "bottomright",
          colors = rev(wader_comparison_colours),
          labels = rev(paste(
            wader_class_values,
            wader_class_labels,
            sep = " — "
          )),
          title = wrap_legend_title(layer$legend_title),
          opacity = opacity
        )
    )
  }

  if (identical(layer$legend_mode, "climate_novelty")) {
    return(
      map |>
        addLegend(
          position = "bottomright",
          colors = climate_novelty_colours,
          labels = climate_novelty_labels,
          title = wrap_legend_title(layer$legend_title),
          opacity = opacity
        )
    )
  }

  if (identical(layer$legend_mode, "relative_abundance")) {
    return(
      map |>
        addLegend(
          position = "bottomright",
          colors = rev(c(
            "#f7f7f7",
            "#dadaeb",
            "#bcbddc",
            "#9e9ac8",
            "#807dba",
            "#6a51a3",
            "#3f007d"
          )),
          labels = c("High", "", "", "", "", "", "Low"),
          title = wrap_legend_title(layer$legend_title),
          opacity = opacity
        )
    )
  }

  map |>
    addLegend(
      position = "bottomright",
      pal = legend_pal_high_first(layer$palette, layer$legend_values),
      values = layer$legend_values,
      labFormat = legend_labels_high_first(layer$legend_values),
      title = wrap_legend_title(layer$legend_title),
      opacity = opacity
    )
}

# The comparison page deliberately uses three woodland bird indices rather
# than listing every individual focal species. Only current-climate
# baseline/scenario layers are used.
make_woodland_index_layer <- function(index_id, scenario_id) {
  row <- woodland_index_lookup |>
    filter(
      source_type == "management",
      climate_id == "current",
      .data$index_id == .env$index_id,
      .data$scenario_id == .env$scenario_id
    ) |>
    slice(1)

  if (nrow(row) != 1) {
    stop("Unknown woodland bird index layer: ", index_id, " / ", scenario_id)
  }

  limits <- c(row$minimum[[1]], row$maximum[[1]])
  raster <- terra::rast(row$comparison_raster_path[[1]])

  if (identical(row$map_kind[[1]], "baseline_abundance")) {
    base_palette <- leaflet::colorNumeric(
      palette = c(
        "#f7f7f7", "#dadaeb", "#bcbddc", "#9e9ac8",
        "#807dba", "#6a51a3", "#3f007d"
      ),
      domain = limits,
      na.color = "transparent"
    )
    index_palette <- function(values) {
      clamped_values <- pmin(pmax(values, limits[[1]]), limits[[2]])
      scaled_values <- (
        (clamped_values - limits[[1]]) /
          (limits[[2]] - limits[[1]])
      )
      colour_values <- limits[[1]] +
        scaled_values^0.65 * (limits[[2]] - limits[[1]])
      base_palette(colour_values)
    }
    attributes(index_palette) <- attributes(base_palette)

    return(list(
      raster = raster,
      palette = index_palette,
      legend_values = limits,
      legend_title = row$legend_title[[1]],
      legend_mode = "relative_abundance",
      display_label = row$map_label[[1]]
    ))
  }

  display_limit <- max(abs(limits))
  raster <- 100 * raster / row$baseline_q95_reference[[1]]
  base_palette <- leaflet::colorNumeric(
    palette = management_palette,
    domain = c(-display_limit, display_limit),
    na.color = "transparent"
  )
  change_palette <- function(values) {
    base_palette(emphasise_scaled_change(values, display_limit))
  }
  attributes(change_palette) <- attributes(base_palette)

  list(
    raster = raster,
    palette = change_palette,
    legend_values = c(-display_limit, display_limit),
    legend_title = row$legend_title[[1]],
    legend_mode = "numeric_change",
    display_label = row$map_label[[1]]
  )
}

# Searchable catalogue used by both panes of the linked map comparison.
comparison_map_catalog <- bind_rows(
  wader_comparison_lookup |>
    transmute(
      map_key = paste("wader", layer_id, sep = "::"),
      map_group = "Wader Planning indices",
      map_label = layer_label,
      map_type = "wader",
      species = NA_character_,
      climate_id = NA_character_,
      scenario_id = NA_character_,
      layer_id = layer_id
    ),
  woodland_index_lookup |>
    filter(
      source_type == "management",
      climate_id == "current"
    ) |>
    transmute(
      map_key = paste("woodland_index", index_id, scenario_id, sep = "::"),
      map_group = if_else(
        scenario_id == "baseline",
        "Woodland bird index baselines",
        "Woodland bird index scenarios"
      ),
      map_label = map_label,
      map_type = "woodland_index",
      species = index_id,
      climate_id = climate_id,
      scenario_id = scenario_id,
      layer_id = NA_character_
    )
) |>
  distinct(map_key, .keep_all = TRUE)

comparison_map_choices <- lapply(
  split(comparison_map_catalog, comparison_map_catalog$map_group),
  function(group_rows) {
    setNames(group_rows$map_key, group_rows$map_label)
  }
)

comparison_map_label <- function(map_key) {
  row <- match(map_key, comparison_map_catalog$map_key)

  if (length(map_key) != 1 || is.na(row)) {
    stop("Unknown comparison map: ", paste(map_key, collapse = ", "))
  }

  comparison_map_catalog$map_label[[row]]
}

resolve_comparison_layer <- function(map_key) {
  catalog_row <- comparison_map_catalog |>
    filter(.data$map_key == .env$map_key) |>
    slice(1)

  if (nrow(catalog_row) != 1) {
    stop("Unknown comparison map: ", map_key)
  }

  map_type <- catalog_row$map_type[[1]]

  layer <- switch(
    map_type,
    wader = {
      answer <- make_wader_comparison_layer(catalog_row$layer_id[[1]])
      answer$legend_values <- answer$limits
      answer$legend_mode <- "wader_index"
      answer
    },
    woodland_index = make_woodland_index_layer(
        catalog_row$species[[1]],
        catalog_row$scenario_id[[1]]
    ),
    stop("Unsupported comparison map type: ", map_type)
  )

  layer$display_label <- catalog_row$map_label[[1]]
  layer
}

management_raster_pair <- function(
  species,
  climate,
  scenario
) {
  scenario_row <- management_raster_lookup |>
    filter(
      .data$species == .env$species,
      .data$climate_id == .env$climate,
      .data$scenario_id == .env$scenario
    ) |>
    slice(1)

  baseline_row <- management_raster_lookup |>
    filter(
      .data$species == .env$species,
      .data$climate_id == .env$climate,
      .data$scenario_id == "baseline"
    ) |>
    slice(1)

  if (nrow(scenario_row) != 1 || nrow(baseline_row) != 1) {
    stop(
      "Cannot resolve woodland scenario and baseline rasters for ",
      species, " / ", climate, " / ", scenario
    )
  }

  list(
    baseline_raster_path = baseline_row$raster_path[[1]],
    absolute_change_raster_path =
      scenario_row$absolute_change_raster_path[[1]]
  )
}

tow_raster_pair <- function(species, scenario) {
  baseline_scenario <- tow_baseline_scenario_id(scenario)

  scenario_row <- tow_raster_lookup |>
    filter(
      .data$species == .env$species,
      .data$scenario_id == .env$scenario
    ) |>
    slice(1)

  baseline_row <- tow_raster_lookup |>
    filter(
      .data$species == .env$species,
      .data$scenario_id == .env$baseline_scenario
    ) |>
    slice(1)

  if (nrow(scenario_row) != 1 || nrow(baseline_row) != 1) {
    stop(
      "Cannot resolve TOW scenario and baseline rasters for ",
      species, " / ", scenario
    )
  }

  list(
    baseline_raster_path = baseline_row$raster_path[[1]],
    absolute_change_raster_path =
      scenario_row$absolute_change_raster_path[[1]]
  )
}

draw_feature_to_sf <- function(feature) {
  if (is.null(feature) || is.null(feature$geometry)) {
    stop("No drawn geometry was supplied.")
  }

  feature_collection <- list(
    type = "FeatureCollection",
    features = list(feature)
  )

  temporary_geojson <- tempfile(fileext = ".geojson")
  on.exit(unlink(temporary_geojson), add = TRUE)

  writeLines(
    jsonlite::toJSON(
      feature_collection,
      auto_unbox = TRUE,
      null = "null",
      digits = NA
    ),
    temporary_geojson,
    useBytes = TRUE
  )

  polygon <- sf::st_read(
    temporary_geojson,
    quiet = TRUE
  )

  if (nrow(polygon) != 1) {
    stop("The drawn feature could not be read as one area.")
  }

  geometry_type <- as.character(sf::st_geometry_type(polygon))

  if (!geometry_type %in% c("POLYGON", "MULTIPOLYGON")) {
    stop("Please draw an area rather than a point or line.")
  }

  polygon |>
    sf::st_make_valid() |>
    sf::st_transform(4326)
}

prepare_user_polygon <- function(polygon) {
  polygon <- polygon |>
    sf::st_make_valid() |>
    sf::st_transform(4326)

  polygon_27700 <- sf::st_transform(polygon, 27700)
  area_km2 <- as.numeric(sf::st_area(polygon_27700)) / 1000000

  if (!is.finite(area_km2) || area_km2 <= 0) {
    stop("The drawn area has no measurable size.")
  }

  if (area_km2 > max_user_polygon_area_km2) {
    stop(
      paste0(
        "The drawn area is ",
        formatC(area_km2, format = "f", digits = 1, big.mark = ","),
        " km². User-drawn areas are limited to ",
        formatC(
          max_user_polygon_area_km2,
          format = "f",
          digits = 0,
          big.mark = ","
        ),
        " km². Draw a smaller area or use Select an area > Strategic nature areas."
      )
    )
  }

  list(
    polygon = sf::st_transform(polygon_27700, 4326),
    area_km2 = area_km2
  )
}

weighted_cell_stats <- function(values, weights, cells) {
  usable <- is.finite(values) & is.finite(weights) & weights > 0

  if (!any(usable)) {
    return(list(
      n_cells = 0L,
      weight_sum = 0,
      weighted_mean = NA_real_,
      weighted_sum = NA_real_
    ))
  }

  list(
    n_cells = dplyr::n_distinct(cells[usable]),
    weight_sum = sum(weights[usable]),
    weighted_mean = weighted.mean(values[usable], weights[usable]),
    weighted_sum = sum(values[usable] * weights[usable])
  )
}

scenario_raster_stack <- function(
  baseline_raster_path,
  absolute_change_raster_path
) {
  baseline_raster <- terra::rast(baseline_raster_path)
  names(baseline_raster) <- "baseline_abundance"

  has_change <- !is.na(absolute_change_raster_path) &&
    nzchar(absolute_change_raster_path)

  if (!has_change) {
    return(list(raster = baseline_raster, has_change = FALSE))
  }

  absolute_change_raster <- terra::rast(absolute_change_raster_path)

  if (!isTRUE(terra::compareGeom(
    baseline_raster,
    absolute_change_raster,
    stopOnError = FALSE
  ))) {
    stop(
      "Baseline and absolute-change rasters are not aligned. The deployment ",
      "data are inconsistent."
    )
  }

  names(absolute_change_raster) <- "absolute_change"

  list(
    raster = c(baseline_raster, absolute_change_raster),
    has_change = TRUE
  )
}

# Cell values and the fraction of each cell covered by a polygon. Exact
# extraction is slow for country-sized polygons, so large polygons use a
# coverage raster, which gives the same cell weights much faster. The result has
# the same columns as terra::extract(weights = TRUE, cells = TRUE).
large_polygon_cell_threshold <- 4000L

extract_cell_weights <- function(raster, polygon_vect, exact = TRUE) {
  extent_cells <- terra::ext(polygon_vect) |>
    (\(e) (e$xmax - e$xmin) / terra::res(raster)[1] *
      (e$ymax - e$ymin) / terra::res(raster)[2])()

  if (!isTRUE(exact) || extent_cells < large_polygon_cell_threshold) {
    return(terra::extract(
      raster,
      polygon_vect,
      weights = TRUE,
      exact = exact,
      cells = TRUE
    ))
  }

  # Work through the polygon in horizontal strips: rasterising the whole
  # country at once needs well over 1 GB, more than the hosted app can use.
  template <- raster[[1]]
  poly_ext <- terra::ext(polygon_vect)
  res_y <- terra::res(template)[2]
  strip_height <- res_y * 30
  strip_edges <- seq(poly_ext$ymin, poly_ext$ymax, by = strip_height)
  if (utils::tail(strip_edges, 1) < poly_ext$ymax) {
    strip_edges <- c(strip_edges, poly_ext$ymax)
  }

  cell_numbers <- integer(0)
  weights <- numeric(0)
  for (i in seq_len(length(strip_edges) - 1L)) {
    strip_ext <- terra::ext(
      poly_ext$xmin, poly_ext$xmax, strip_edges[i], strip_edges[i + 1L]
    )
    strip_template <- tryCatch(
      terra::crop(template, strip_ext, snap = "out"),
      error = function(error) NULL
    )
    if (is.null(strip_template)) next
    strip_polygon <- tryCatch(
      terra::crop(polygon_vect, terra::ext(strip_template)),
      error = function(error) NULL
    )
    if (is.null(strip_polygon) || nrow(strip_polygon) == 0) next

    coverage <- terra::rasterize(strip_polygon, strip_template, cover = TRUE)
    coverage_values <- terra::values(coverage, mat = FALSE)
    keep <- which(is.finite(coverage_values) & coverage_values > 0)
    if (length(keep) == 0) next

    strip_cells <- terra::cellFromXY(
      template,
      terra::xyFromCell(strip_template, keep)
    )
    cell_numbers <- c(cell_numbers, strip_cells)
    weights <- c(weights, coverage_values[keep])
    rm(coverage, coverage_values)
  }

  # A cell on a strip boundary can appear twice; keep it once.
  first <- !duplicated(cell_numbers)
  cell_numbers <- cell_numbers[first]
  weights <- weights[first]

  values <- terra::extract(raster, cell_numbers)
  data.frame(
    ID = 1L,
    values,
    cell = cell_numbers,
    weight = weights
  )
}

# Whole-country results (England, Scotland, Wales) are calculated once, offline
# (app_update_scripts/precompute_country_results.R) and stored, because
# calculating them live needs more memory than the hosted app has. The file is
# a list with `scenario_stats`, `wader` and `novelty`; it is read once at start.
country_precomputed <- local({
  path <- file.path(project_dir, "data", "strategic", "country_precomputed.rds")
  if (file.exists(path)) readRDS(path) else NULL
})

stats_columns <- c(
  "baseline_n_cells", "baseline_weight_sum", "baseline_mean",
  "baseline_weighted_sum", "n_intersecting_cells", "scenario_weight_sum",
  "scenario_mean", "scenario_weighted_sum"
)

# Path relative to the project folder, so keys match on any machine.
precomputed_path_key <- function(path) {
  if (length(path) != 1 || is.na(path) || !nzchar(path)) return("none")
  prefix <- paste0(gsub("\\\\", "/", project_dir), "/")
  path <- gsub("\\\\", "/", path)
  if (startsWith(path, prefix)) substring(path, nchar(prefix) + 1L) else path
}

# The id of a whole-country area, or NA for any other polygon.
country_area_id <- function(polygon) {
  if (!all(c(".lnrs_id", ".area_framework") %in% names(polygon))) return(NA)
  if (nrow(polygon) != 1) return(NA)
  data <- as.data.frame(polygon)
  if (!identical(as.character(data$.area_framework[[1]]), "Country")) return(NA)
  as.integer(data$.lnrs_id[[1]])
}

extract_prepared_scenario_stats <- function(
  baseline_raster_path,
  absolute_change_raster_path,
  polygon_3857_vect,
  exact = TRUE
) {
  country_id <- country_area_id(polygon_3857_vect)
  if (!is.na(country_id) && !is.null(country_precomputed$scenario_stats)) {
    stored <- country_precomputed$scenario_stats
    hit <- stored$area_id == country_id &
      stored$baseline_key == precomputed_path_key(baseline_raster_path) &
      stored$change_key == precomputed_path_key(absolute_change_raster_path)
    if (any(hit)) {
      return(tibble::as_tibble(stored[which(hit)[1], stats_columns]))
    }
  }

  raster_stack <- scenario_raster_stack(
    baseline_raster_path,
    absolute_change_raster_path
  )

  extracted <- extract_cell_weights(
    raster_stack$raster,
    polygon_3857_vect,
    exact = exact
  )

  baseline_values <- as.numeric(extracted$baseline_abundance)
  scenario_values <- if (raster_stack$has_change) {
    baseline_values + as.numeric(extracted$absolute_change)
  } else {
    baseline_values
  }

  weights <- as.numeric(extracted$weight)
  cells <- as.integer(extracted$cell)
  baseline <- weighted_cell_stats(baseline_values, weights, cells)
  scenario <- weighted_cell_stats(scenario_values, weights, cells)

  tibble(
    baseline_n_cells = baseline$n_cells,
    baseline_weight_sum = baseline$weight_sum,
    baseline_mean = baseline$weighted_mean,
    baseline_weighted_sum = baseline$weighted_sum,
    n_intersecting_cells = scenario$n_cells,
    scenario_weight_sum = scenario$weight_sum,
    scenario_mean = scenario$weighted_mean,
    scenario_weighted_sum = scenario$weighted_sum
  )
}

extract_wader_class_summary <- function(polygon_4326) {
  country_id <- country_area_id(polygon_4326)
  if (!is.na(country_id) && !is.null(country_precomputed$wader[[as.character(country_id)]])) {
    return(country_precomputed$wader[[as.character(country_id)]])
  }

  index_order <- c(
    "curlew_index",
    "farmland_wader_index",
    "all_wader_index"
  )
  rows <- wader_comparison_lookup |>
    filter(layer_id %in% index_order) |>
    mutate(index_order = match(layer_id, index_order)) |>
    arrange(index_order)

  if (!identical(as.character(rows$layer_id), index_order)) {
    stop("Cannot resolve all three wader-index class rasters.")
  }

  raster_stack <- terra::rast(rows$raster_path)
  names(raster_stack) <- index_order

  cell_area <- terra::cellSize(raster_stack[[1]], unit = "km")
  names(cell_area) <- "cell_area_km2"

  # Repair self-intersecting boundaries before extraction, before and after
  # reprojection, so complex polygons do not stop the summary.
  polygon_vect <- terra::vect(
    sf::st_make_valid(
      sf::st_transform(sf::st_make_valid(polygon_4326), terra::crs(raster_stack))
    )
  )
  extracted <- extract_cell_weights(
    c(raster_stack, cell_area),
    polygon_vect,
    exact = TRUE
  )

  purrr::map_dfr(index_order, function(index_id) {
    index_label <- rows$layer_label[match(index_id, rows$layer_id)]
    classes <- as.integer(round(extracted[[index_id]]))
    land_area_km2 <- as.numeric(extracted$weight) *
      as.numeric(extracted$cell_area_km2)
    usable <-
      classes %in% wader_class_values &
      is.finite(land_area_km2) &
      land_area_km2 > 0

    class_areas <- tibble(
      wader_class = classes[usable],
      land_area_km2 = land_area_km2[usable],
      cell = extracted$cell[usable]
    ) |>
      group_by(wader_class) |>
      summarise(
        land_area_km2 = sum(land_area_km2),
        n_intersecting_tetrads = n_distinct(cell),
        .groups = "drop"
      )

    tibble(wader_class = wader_class_values) |>
      left_join(class_areas, by = "wader_class") |>
      mutate(
        land_area_km2 = coalesce(land_area_km2, 0),
        n_intersecting_tetrads = coalesce(n_intersecting_tetrads, 0L),
        mapped_area_km2 = sum(land_area_km2),
        percentage_of_mapped_area = if_else(
          mapped_area_km2 > 0,
          100 * land_area_km2 / mapped_area_km2,
          NA_real_
        ),
        index_id = index_id,
        index_label = index_label,
        class_label = unname(
          wader_class_label_lookup[as.character(wader_class)]
        )
      ) |>
      select(
        index_id,
        index_label,
        wader_class,
        class_label,
        percentage_of_mapped_area,
        land_area_km2,
        mapped_area_km2,
        n_intersecting_tetrads
      )
  })
}

# The on-screen table shows the Curlew and farmland wader indices only;
# downloads keep every index.
wader_class_summary_table <- function(summary_data) {
  table_data <- summary_data |>
    filter(index_id %in% c("curlew_index", "farmland_wader_index")) |>
    mutate(
      class_label = factor(class_label, levels = wader_class_labels),
      percentage_of_mapped_area = round(percentage_of_mapped_area, 1)
    )

  table_data |>
    select(
      area_name,
      index_label,
      class_label,
      percentage_of_mapped_area
    ) |>
    tidyr::pivot_wider(
      names_from = class_label,
      values_from = percentage_of_mapped_area
    ) |>
    rename(Area = area_name, `Wader index` = index_label)
}

append_wader_class_download_columns <- function(results, summary_data) {
  if (nrow(results) == 0) {
    return(results)
  }

  class_columns <- summary_data |>
    mutate(
      column_name = paste0(
        index_label,
        ": ",
        class_label,
        " (% of mapped area)"
      )
    ) |>
    select(area_name, column_name, percentage_of_mapped_area) |>
    tidyr::pivot_wider(
      names_from = column_name,
      values_from = percentage_of_mapped_area
    )

  left_join(results, class_columns, by = c("Area" = "area_name"))
}

# Share of an area's tetrads (tetrad centres inside the area) whose projected
# 2061-2080 climate has no analogue, or fewer than 10, in 2021-2040.
extract_climate_novelty_summary <- function(polygon) {
  country_id <- country_area_id(polygon)
  if (!is.na(country_id) && !is.null(country_precomputed$novelty[[as.character(country_id)]])) {
    return(country_precomputed$novelty[[as.character(country_id)]])
  }

  polygon_27700 <- sf::st_make_valid(sf::st_transform(polygon, 27700))
  inside <- lengths(sf::st_intersects(climate_novelty_points, polygon_27700)) > 0
  counts <- climate_novelty_points$analogue_tetrads[inside]

  tibble(
    novelty_tetrads = length(counts),
    no_analogue_pct = if (length(counts) > 0) 100 * mean(counts == 0) else NA_real_,
    few_analogues_pct = if (length(counts) > 0) 100 * mean(counts < 10) else NA_real_
  )
}

# Workbook for the area downloads: predictions (one row per area, species or
# index, climate period and scenario), an area summary (one row per area) and
# notes explaining the columns and the uncertainty information.
prepare_results_workbook <- function(results, wader_summary,
                                     novelty_summary = NULL) {
  predictions <- tibble(
    Area = results$area_name,
    `Scenario type` = results$scenario_type,
    `Species or index` = results$species_name,
    `Model reliability rating` = vapply(
      seq_len(nrow(results)),
      function(i) model_reliability_level(
        results$species[[i]],
        tow = results$scenario_type[[i]] == "Trees outside woodland"
      ),
      character(1)
    ),
    `Climate period` = results$climate_label,
    Scenario = results$scenario_label,
    `Baseline abundance index` = round(results$baseline_mean, 3),
    `Predicted change from baseline (%)` = round(results$percent_mean_change, 2)
  )

  area_summary <- results |>
    group_by(area_name) |>
    summarise(
      `Area (km²)` = round(first(area_km2), 2),
      `Intersecting tetrads` = as.integer(max(n_intersecting_cells)),
      .groups = "drop"
    ) |>
    rename(Area = area_name)

  if (!is.null(novelty_summary) && nrow(novelty_summary) > 0) {
    area_summary <- left_join(
      area_summary,
      novelty_summary |>
        transmute(
          Area = area_name,
          `Tetrads with no 2061-2080 climate analogue (%)` =
            round(no_analogue_pct, 1),
          `Tetrads with fewer than 10 climate analogues (%)` =
            round(few_analogues_pct, 1)
        ),
      by = "Area"
    )
  }
  area_summary <- append_wader_class_download_columns(area_summary, wader_summary) |>
    mutate(across(ends_with("(% of mapped area)"), ~ round(.x, 1)))

  notes <- tibble(
    Item = c(
      "Tool",
      "Downloaded",
      "Sheet: Predictions",
      "Sheet: Area summary",
      "Intersecting tetrads",
      "Baseline abundance index",
      "Predicted change from baseline (%)",
      "Model reliability rating",
      "Tetrads with no 2061-2080 climate analogue (%)",
      "Tetrads with fewer than 10 climate analogues (%)",
      "Wader class columns",
      "Interpretation"
    ),
    Description = c(
      "Woodland Opportunities, https://woodland-opportunities.data.bto.org/",
      format(Sys.Date(), "%d %B %Y"),
      "One row per area, species or index, climate period and scenario.",
      "One row per area: size, number of tetrads, climate novelty and the share of the mapped area in each wader class.",
      "Number of 2 x 2 km tetrads whose cells intersect the area, so it includes tetrads that are only partly inside it.",
      "Predicted relative abundance index for the area under the baseline for the same climate period.",
      "Predicted change in the area's abundance index under the scenario, relative to the baseline for the same climate period.",
      paste0(
        "Plain-language reading of the species model's cross-validation ",
        "(rank correlation): Higher (0.50 or more), Moderate (0.30 to ",
        "0.49) or Lower (below 0.30). Mixed for the grouped indices, which ",
        "combine species with different ratings. See the Uncertainty tab. ",
        "Trees outside woodland rows use the ratings of the England models."
      ),
      paste0(
        "Share of the area's tetrads whose projected 2061-2080 March-July ",
        "temperature and rainfall do not occur in any 2021-2040 tetrad, so ",
        "future-climate predictions there are extrapolations. Applies to all ",
        "species and to future-climate rows."
      ),
      "As above, for tetrads with fewer than 10 similar 2021-2040 tetrads.",
      "Percentage of the area's mapped land in each class of the breeding-wader maps (Calladine et al., 2022).",
      paste0(
        "The predictions are relative abundance estimates from statistical ",
        "models. The reliability rating and climate novelty columns indicate ",
        "how far to trust them; uncertainty around individual predictions is ",
        "not quantified. The results are for strategic scenario testing and ",
        "early-stage screening and are not indicators of where woodland should ",
        "be planted or of woodland suitability. The bird data are from the ",
        "Bird Atlas 2007-11."
      )
    )
  )

  list(
    Predictions = predictions,
    `Area summary` = area_summary,
    Notes = notes
  )
}

# Leaflet holds back the layers of a map drawn while its tab is hidden until it
# is told the map has a size, and that signal can be missed, leaving the map
# blank. Watch each map and send the signal once it is on screen. Resizing a
# hidden map also shifts its centre each time it comes back, so remember the
# view while the map is visible and restore it on return.
keep_view_when_hidden <- function(map) {
  htmlwidgets::onRender(map, "
    function(el, x) {
      var map = this;
      var view = null;
      var wasHidden = false;
      var visible = function() {
        return el.offsetWidth > 10 && el.offsetHeight > 10;
      };
      var remember = function() {
        if (!wasHidden && visible() && map._loaded) {
          view = {centre: map.getCenter(), zoom: map.getZoom()};
        }
      };
      if (el.mapObserver) el.mapObserver.disconnect();
      if (el.mapRemember) map.off('moveend', el.mapRemember);
      el.mapRemember = remember;
      map.on('moveend', remember);
      remember();
      el.mapObserver = new ResizeObserver(function() {
        if (!visible()) {
          wasHidden = true;
          return;
        }
        map.invalidateSize({animate: false, pan: false});
        if (map.leafletr && map.leafletr.pendingRenderData) {
          var widget = HTMLWidgets.find('#' + el.id);
          if (widget) widget.resize(el.offsetWidth, el.offsetHeight);
        }
        if (wasHidden && view) {
          map.setView(view.centre, view.zoom, {animate: false});
        }
        wasHidden = false;
        remember();
      });
      el.mapObserver.observe(el);
    }
  ")
}

# Drawing toolbar for user areas. Editing is off because a saved area is a
# copy, so changing the drawn shape would not change it.
add_aoi_draw_toolbar <- function(map) {
  leaflet.extras::addDrawToolbar(
    map,
    targetGroup = "Drawn area",
    polylineOptions = FALSE,
    markerOptions = FALSE,
    circleOptions = FALSE,
    circleMarkerOptions = FALSE,
    rectangleOptions = FALSE,
    polygonOptions = leaflet.extras::drawPolygonOptions(
      showArea = TRUE,
      metric = TRUE
    ),
    editOptions = FALSE,
    singleFeature = TRUE
  )
}

# Trees outside woodland predictions cover England only.
tow_available_for_area <- function(area_id) {
  row <- lnrs_sf[lnrs_sf$.lnrs_id == as.integer(area_id), , drop = FALSE]
  nrow(row) == 1 && (
    row$.area_framework[[1]] == "England LNRS" ||
      row$.lnrs_name[[1]] == "England"
  )
}

# Polygons from a previously downloaded file of saved areas.
read_saved_areas_file <- function(path, max_areas = 20) {
  areas <- tryCatch(
    sf::st_read(path, quiet = TRUE),
    error = function(error) {
      stop("The file could not be read. Use a .geojson file saved from here.")
    }
  )
  is_polygon <- as.character(sf::st_geometry_type(areas)) %in%
    c("POLYGON", "MULTIPOLYGON")
  areas <- areas[is_polygon, ]

  if (nrow(areas) == 0) stop("The file contains no areas.")
  if (nrow(areas) > max_areas) {
    stop("The file has more than ", max_areas, " areas.")
  }
  if (is.na(sf::st_crs(areas))) sf::st_crs(areas) <- 4326

  names_in <- if ("name" %in% names(areas)) {
    trimws(as.character(areas$name))
  } else {
    rep("", nrow(areas))
  }
  blank <- is.na(names_in) | names_in == ""
  names_in[blank] <- paste("Area", which(blank))

  lapply(seq_len(nrow(areas)), function(i) {
    one <- sf::st_sf(geometry = sf::st_geometry(areas)[i])
    list(
      name = substr(names_in[[i]], 1, 80),
      polygon = prepare_user_polygon(one)$polygon
    )
  })
}
