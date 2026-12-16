# Figure 1: climate novelty for 2061-2080.
# Run from the woodland_opportunities folder:  Rscript submission/figure_1.R
suppressPackageStartupMessages(library(ggplot2))
x <- readRDS("deployment_folder/data/lookups/climate_novelty_tetrads.rds")
x$cls <- cut(x$analogue_tetrads, c(-Inf, 0, 9, 99, 499, Inf),
             labels = c("None (novel climate)", "1–9 tetrads",
                        "10–99", "100–499", "500 or more"))
cols <- stats::setNames(c("#8B0000", "#E34A33", "#FEC44F", "#A1D99B", "#238443"),
                        levels(x$cls))
p <- ggplot(x, aes(easting / 1000, northing / 1000, fill = cls)) +
  geom_raster() +
  coord_equal() +
  scale_fill_manual(values = cols, drop = FALSE,
                    name = "2021–2040 tetrads with a similar\nMarch–July climate to 2061–2080") +
  theme_void(base_size = 11) +
  theme(legend.title = element_text(size = 9), plot.margin = margin(5, 5, 5, 5),
        legend.box.margin = margin(0, 0, 68, 0))
ggsave("submission/figures/Figure_1.png", p,
       width = 6.4, height = 6.4, dpi = 300, bg = "white")
