# title: 03b_main_analysis_plot.R
# author: Rayane Haddadj
# year: 2026

# INITIALIZATION ----
library(data.table)
library(cowplot)

source("code/00b_functions_analysis.R")

estimates_dir <- file.path("outputs", "models", "main_analysis")
rds <- "estimates.RDS"
coxph_m1 <- readRDS(file.path(estimates_dir, "coxph_age_adjusted_rcs",   rds))
coxph_m2 <- readRDS(file.path(estimates_dir, "coxph_fully_adjusted_rcs", rds))
zinb_m1 <-  readRDS(file.path(estimates_dir, "zinb_age_adjusted_rcs",    rds))
zinb_m2 <-  readRDS(file.path(estimates_dir, "zinb_fully_adjusted_rcs",  rds))

# PLOT ESTIMATES ----
# coxph models
p_coxph_m1 <- plot.estimates(
  data = coxph_m1,
  exposure = "walking",
  x_title = "Daily walking",
  y_title = "Hazard ratio",
  output_dir = "main_analysis",
  file_name = "coxph_age_adjusted_rcs",
  y = "log10",
  return_plot = TRUE
)
p_coxph_m2 <- plot.estimates(
  data = coxph_m2,
  exposure = "walking",
  x_title = "Daily walking",
  y_title = "Hazard ratio",
  output_dir = "main_analysis",
  file_name = "coxph_fully_adjusted_rcs",
  y = "log10",
  return_plot = TRUE
)
layout <- plot_grid(p_coxph_m1, p_coxph_m2, labels = "AUTO", ncol = 1)
ggsave(
  "outputs/plots/main_analysis/coxph_dual_plot.png",
  width = 4200,
  height = 5600,
  units = "px",
  dpi = 600
)
ggsave(
  "outputs/plots/main_analysis/coxph_dual_plot.pdf",
  width = 7,
  height = 9.33,
  units = "in"
)

# zi negative binomial models
p_zinb_m1 <- plot.estimates(
  data = zinb_m1,
  exposure = "walking",
  x_title = "Daily walking",
  y_title = "Number of back pain-related contact",
  return_plot = TRUE
)
p_zinb_m2 <- plot.estimates(
  data = zinb_m2,
  exposure = "walking",
  x_title = "Daily walking",
  y_title = "Number of back pain-related contact",
  return_plot = TRUE
)
layout <- plot_grid(p_zinb_m1, p_zinb_m2, labels = "AUTO", ncol = 1)
ggsave(
  "outputs/plots/main_analysis/zinb_dual_plot.png",
  width = 4200,
  height = 5600,
  units = "px",
  dpi = 600
)
ggsave(
  "outputs/plots/main_analysis/zinb_dual_plot.pdf",
  width = 7,
  height = 9.33,
  units = "in"
)