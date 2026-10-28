# Plots for the Case studies tab. Also used to draw the manuscript figure.

# Willow Warbler: each band's predicted abundance as a percentage of the
# current GB total, with and without new woodland, so that proportional changes
# can be read against how much of the population each band holds. Labels give
# the change against the same band's 2021-2040 baseline with no new woodland.
# `eligible` gives the tetrads that can take woodland in each band.
cs_ww_context_plot <- function(context, eligible, ww_table, base_size = 12) {
  n_eligible <- eligible[eligible$scenario_id == "scattered_regeneration", ]
  band_labels <- stats::setNames(
    paste0(
      vapply(
        strwrap(n_eligible$Band, width = 26, simplify = FALSE),
        paste, character(1), collapse = "\n"
      ),
      "\n", format(n_eligible$n_eligible, big.mark = ","), " eligible tetrads"
    ),
    n_eligible$Band
  )

  situations <- c(
    "2021\u20132040, no new woodland",
    "2061\u20132080, no new woodland",
    "2061\u20132080 + structurally complex woodland",
    "2061\u20132080 + low-canopy woodland"
  )
  signed_pct <- function(x) {
    paste0(ifelse(x > 0, "+", ifelse(x < 0, "\u2212", "")),
           formatC(abs(x), format = "f", digits = 0), "%")
  }
  changes <- data.frame(
    Band = rep(as.character(ww_table$Band), 3),
    situation = rep(situations[2:4], each = nrow(ww_table)),
    label = signed_pct(c(
      ww_table$`Climate change alone (%)`,
      ww_table$net_future_2061_2080_ancient_type_expansion,
      ww_table$net_future_2061_2080_scattered_regeneration
    )),
    stringsAsFactors = FALSE
  )
  context <- merge(context, changes, by = c("Band", "situation"), all.x = TRUE)
  context$situation <- factor(context$situation, levels = situations)
  context$Band <- factor(context$Band, levels = n_eligible$Band)
  dodge <- ggplot2::position_dodge(0.8)

  ggplot2::ggplot(
    context,
    ggplot2::aes(Band, pct_of_current_total, fill = situation)
  ) +
    ggplot2::geom_col(position = dodge, width = 0.75) +
    ggplot2::geom_text(
      ggplot2::aes(label = label), position = dodge, vjust = -0.4,
      size = base_size / 4.4, na.rm = TRUE
    ) +
    ggplot2::scale_x_discrete(labels = band_labels) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.08))) +
    ggplot2::scale_fill_manual(
      values = stats::setNames(
        c("#bdbdbd", "#636363", "#a1d99b", "#238b45"), situations
      ),
      name = NULL
    ) +
    ggplot2::labs(
      x = NULL,
      y = "Predicted Willow Warbler abundance\n(% of the current GB total)"
    ) +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 2)) +
    ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      legend.position = "top",
      panel.grid.major.x = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(size = base_size - 3)
    )
}

# Scotland: for example local authorities in the west and east, the gain in the
# bird index each woodland type is expected to suit (so the two scenarios can be
# compared on one scale), beside the share of tetrads in the High or Very high
# Curlew classes.
cs_scotland_plot <- function(case_study_data, base_size = 12) {
  groups <- list(
    West = c("Argyll and Bute", "North Ayrshire"),
    East = c("Angus", "Aberdeenshire", "Scottish Borders")
  )
  la <- case_study_data$scot_la
  la <- la[la$climate_id == "current", ]
  wader <- case_study_data$la_wader
  curlew <- "Curlew class high or very high (%)"
  gain <- function(unit, scenario, area) {
    rows <- la[la$unit_label == unit & la$scenario_id == scenario, ]
    rows$change_pct[match(area, rows$grp)]
  }

  areas <- unlist(groups, use.names = FALSE)
  side <- rep(names(groups), lengths(groups))
  series <- c(
    "Structurally complex woodland: gain in Mature woodland bird index",
    "Low-canopy woodland: gain in Shrub-favouring bird index",
    "Curlew priority land: tetrads in High or Very high classes"
  )
  panels <- c("Gain in the bird index (%)", "Overlap with breeding Curlew (%)")
  d <- data.frame(
    area = rep(areas, 3),
    side = rep(side, 3),
    series = factor(rep(series, each = length(areas)), levels = series),
    panel = factor(
      rep(panels[c(1, 1, 2)], each = length(areas)), levels = panels
    ),
    value = c(
      gain("Mature woodland bird index", "ancient_type_expansion", areas),
      gain("Shrub-favouring bird index", "scattered_regeneration", areas),
      wader[[curlew]][match(areas, wader$Area)]
    ),
    stringsAsFactors = FALSE
  )
  d$area <- factor(d$area, levels = rev(areas))
  d$side <- factor(d$side, levels = c("West", "East"))
  d$label <- paste0(ifelse(d$series == series[3], "", "+"),
                    formatC(d$value, format = "f", digits = 0), "%")
  dodge <- ggplot2::position_dodge(width = 0.8, reverse = TRUE)

  ggplot2::ggplot(d, ggplot2::aes(value, area, fill = series)) +
    ggplot2::geom_col(
      data = d[d$series != series[3], ], position = dodge, width = 0.75
    ) +
    ggplot2::geom_text(
      data = d[d$series != series[3], ], ggplot2::aes(label = label),
      position = dodge, hjust = -0.15, size = base_size / 3.8
    ) +
    ggplot2::geom_col(data = d[d$series == series[3], ], width = 0.75) +
    ggplot2::geom_text(
      data = d[d$series == series[3], ], ggplot2::aes(label = label),
      hjust = -0.15, size = base_size / 3.8
    ) +
    ggplot2::facet_grid(side ~ panel, scales = "free", space = "free_y",
                        switch = "y") +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0, 0.22))) +
    ggplot2::scale_fill_manual(
      values = stats::setNames(c("#238b45", "#6baed6", "#d95f0e"), series),
      name = NULL
    ) +
    ggplot2::labs(x = NULL, y = NULL) +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 3, byrow = TRUE)) +
    ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      legend.position = "top",
      legend.justification = "left",
      panel.grid = ggplot2::element_blank(),
      strip.text.y.left = ggplot2::element_text(angle = 0, face = "bold"),
      strip.placement = "outside",
      strip.text.x = ggplot2::element_text(face = "bold"),
      axis.text.x = ggplot2::element_blank()
    )
}
