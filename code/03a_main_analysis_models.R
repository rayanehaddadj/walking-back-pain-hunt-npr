# title: 03a_main_analysis_models.R
# author: Rayane Haddadj
# year: 2026

# INITIALIZATION ----
library(data.table)

source("code/00b_functions_analysis.R")

hunt_df <- readRDS("data/cleaned_data/data_for_analysis.RDS")
hunt_valid <- hunt_df[analysis == 1]

# COX PH MODELS ----
# model adjustments
adjustment_cox <- c(
  "sex",
  "education",
  "work_status",
  "income",
  "smoking",
  "depression"
)

# age-adjusted analysis
custom.glm(
  data = hunt_valid,
  model_type ="coxph",
  outcome = "first_event",
  time_scale = c("age_t0", "age_fu"),
  exposure = "walking",
  exposure_transform = "rcs",
  covariates = NULL, 
  output_dir = "main_analysis/coxph_age_adjusted_rcs"
)

# fully adjusted analysis
custom.glm(
  data = hunt_valid,
  model_type ="coxph",
  outcome = "first_event",
  time_scale = c("age_t0", "age_fu"),
  exposure = "walking",
  exposure_transform = "rcs",
  covariates = adjustment_cox, 
  output_dir = "main_analysis/coxph_fully_adjusted_rcs"
)

# ZI NEGATIVE BINOMIAL MODELS ----
# model adjustments
adjustment_zinb <- c(
  "age_t0",
  "sex",
  "education",
  "work_status",
  "income",
  "smoking",
  "depression"
)

# age-adjusted analysis
custom.glm(
  data = hunt_valid,
  model_type ="zinb",
  outcome = "n_contact",
  offset = "followup_d",
  exposure = "walking",
  exposure_transform = "rcs",
  covariates = "age_t0", 
  output_dir = "main_analysis/zinb_age_adjusted_rcs"
)

# fully adjusted analysis
custom.glm(
  data = hunt_valid,
  model_type ="zinb",
  outcome = "n_contact",
  offset = "followup_d",
  exposure = "walking",
  exposure_transform = "rcs",
  covariates = adjustment_zinb, 
  output_dir = "main_analysis/zinb_fully_adjusted_rcs"
)