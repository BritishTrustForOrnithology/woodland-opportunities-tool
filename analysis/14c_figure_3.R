# Figure 3: Willow Warbler by band of northing. Plotting code lives in the app.
# Run from the woodland_opportunities folder:  Rscript submission/figure_3.R
suppressPackageStartupMessages(library(ggplot2))
source("deployment_folder/R/04_case_study_plots.R")
x <- readRDS("deployment_folder/data/case_studies/case_studies.rds")
ggsave("submission/figures/Figure_3.png",
       cs_ww_context_plot(x$ww_context, x$ww_eligible, x$ww_table, base_size = 11),
       width = 8, height = 5.2, dpi = 300, bg = "white")
