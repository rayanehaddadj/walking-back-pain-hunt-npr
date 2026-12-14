# title: 04sa_sensitivity_analysis_models.R
# author: Rayane Haddadj
# year: 2026

# INITIALIZATION ----
library(data.table)

source("code/00b_functions_analysis.R")

hunt_df <- readRDS("data/cleaned_data/data_for_analysis.RDS")
hunt_valid <- hunt_df[analysis == 1]

adjustment_cox <- c(
  "sex",
  "education",
  "work_status",
  "income",
  "smoking",
  "depression"
)

# QUARTER-BASED ANALYSES ----
model_age <- coxph(Surv(age_t0, age_fu, first_event) ~ walk_qrt, hunt_valid)
model_full <- coxph(Surv(age_t0, age_fu, first_event) ~ walk_qrt + sex + education + income + work_status + smoking + depression, hunt_valid)

# BACK PAIN AS MAIN REASON OF CONTACT ----
custom.glm(
  data = hunt_valid,
  model_type ="coxph",
  outcome = "first_event_main",
  time_scale = c("age_t0", "age_fu_main"),
  exposure = "walking",
  exposure_transform = "rcs",
  covariates = adjustment_cox, 
  output_dir = "sensitivity_analysis/back_pain_main_reason"
)

# NO CONTACT +/- 1-YEAR AROUND BASELINE ----
hunt_contact_2y <- hunt_valid[no_contact_2y == 1]
custom.glm(
  data = hunt_contact_2y,
  model_type ="coxph",
  outcome = "first_event",
  time_scale = c("age_t0", "age_fu"),
  exposure = "walking",
  exposure_transform = "rcs",
  covariates = adjustment_cox,
  output_dir = "sensitivity_analysis/no_contact_2_years"
)

# NO CHRONIC PAIN AT BASELINE ----
hunt_no_chr_p <- hunt_valid[chronic_pain == 0]
custom.glm(
  data = hunt_no_chr_p,
  model_type ="coxph",
  outcome = "first_event",
  time_scale = c("age_t0", "age_fu"),
  exposure = "walking",
  exposure_transform = "rcs",
  covariates = adjustment_cox, 
  output_dir = "sensitivity_analysis/no_chronic_pain_baseline"
)

# NO RECENT PAIN ----
hunt_pain_l4w <- hunt_valid[pain_l4w <= 3]
custom.glm(
  data = hunt_pain_l4w,
  model_type ="coxph",
  outcome = "first_event",
  time_scale = c("age_t0", "age_fu"),
  exposure = "walking",
  exposure_transform = "rcs",
  covariates = adjustment_cox, 
  output_dir = "sensitivity_analysis/no_recent_pain"
)

# NO POOR HEALTH STATUS ----
hunt_health_status <- hunt_valid[health_status >= 3]
custom.glm(
  data = hunt_health_status,
  model_type ="coxph",
  outcome = "first_event",
  time_scale = c("age_t0", "age_fu"),
  exposure = "walking",
  exposure_transform = "rcs",
  covariates = adjustment_cox, 
  output_dir = "sensitivity_analysis/health_status"
)

# NO HISTORY OF DIABETES/CANCER/CVD ----
hunt_chr_dis <- hunt_valid[n_chronic_disease == 0]
custom.glm(
  data = hunt_chr_dis,
  model_type ="coxph",
  outcome = "first_event",
  time_scale = c("age_t0", "age_fu"),
  exposure = "walking",
  exposure_transform = "rcs",
  covariates = adjustment_cox, 
  output_dir = "sensitivity_analysis/no_chronic_disease"
)

# >= 4 VALID DAYS OF ACCELEROMETRY ----
hunt_acc_4d <- hunt_valid[n_valid_d >= 4]
custom.glm(
  data = hunt_acc_4d,
  model_type ="coxph",
  outcome = "first_event",
  time_scale = c("age_t0", "age_fu"),
  exposure = "walking",
  exposure_transform = "rcs",
  covariates = adjustment_cox, 
  output_dir = "sensitivity_analysis/accelerometer_4_valid_days"
)