# Figure 2: example Scottish local authorities. Plotting code lives in the app.
# Run from the woodland_opportunities folder:  Rscript submission/figure_2.R
suppressPackageStartupMessages(library(ggplot2))
source("deployment_folder/R/04_case_study_plots.R")
x <- readRDS("deployment_folder/data/case_studies/case_studies.rds")
ggsave("submission/figures/Figure_2.png",
       cs_scotland_plot(x, base_size = 11),
       width = 8.5, height = 4.6, dpi = 300, bg = "white")
