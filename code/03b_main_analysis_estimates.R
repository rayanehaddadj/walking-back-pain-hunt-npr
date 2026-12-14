# title: 03b_main_analysis_estimates
# author: Rayane Haddadj
# year: 2026

# INITIALIZATION ----
library(data.table)

source("code/00b_functions_analysis.R")

hunt_df <- readRDS("data/cleaned_data/data_for_analysis.RDS")
hunt_valid <- hunt_df[analysis == 1]

model_dir <- file.path("outputs", "models", "main_analysis")
rds <- "model.RDS"
coxph_m1 <- readRDS(file.path(model_dir, "coxph_age_adjusted_rcs", rds))
coxph_m2 <- readRDS(file.path(model_dir, "coxph_fully_adjusted_rcs", rds))
zinb_m1 <- readRDS(file.path(model_dir, "zinb_age_adjusted_rcs", rds))
zinb_m2 <- readRDS(file.path(model_dir, "zinb_fully_adjusted_rcs", rds))

# ESTIMATES ----
# cox ph models
estimates.cox(
  data = hunt_valid,
  model = coxph_m1,
  exposure = "walking",
  output_dir = "main_analysis/coxph_age_adjusted_rcs"
)
estimates.cox(
  data = hunt_valid,
  model = coxph_m2,
  exposure = "walking",
  output_dir = "main_analysis/coxph_fully_adjusted_rcs"
)

# zi negative binomial models
estimates.zinb(
  data = hunt_valid,
  model = zinb_m1,
  exposure = "walking",
  output_dir = "main_analysis",
  model_name = "zinb_age_adjusted_rcs"
)
estimates.zinb(
  data = hunt_valid,
  model = zinb_m2,
  exposure = "walking",
  output_dir = "main_analysis",
  model_name = "zinb_fully_adjusted_rcs"
)