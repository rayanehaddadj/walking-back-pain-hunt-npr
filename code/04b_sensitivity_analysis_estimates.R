# title: 04b_sensitivity_analysis_estimates.R
# author: Rayane Haddadj
# year: 2026

# INITIALIZATION ----
library(data.table)

source("code/00b_functions_analysis.R")

hunt_df <- readRDS("data/cleaned_data/data_for_analysis.RDS")
hunt_valid <- hunt_df[analysis == 1]

model_dir <- file.path("outputs", "models", "sensitivity_analysis")
rds <- "model.RDS"

# BACK PAIN AS MAIN REASON OF CONTACT ----
coxph_main_reason <- readRDS(file.path(model_dir, "back_pain_main_reason", rds))
estimates.cox(
  data = hunt_valid,
  model = coxph_main_reason,
  exposure = "walking",
  output_dir = "sensitivity_analysis/back_pain_main_reason"
)

# NO CONTACT +/- 1-YEAR AROUND BASELINE ----
coxph_contact_2y <- readRDS(file.path(model_dir, "no_contact_2_years", rds))
hunt_contact_2y <- hunt_valid[no_contact_2y == 1]
estimates.cox(
  data = hunt_contact_2y,
  model = coxph_contact_2y,
  exposure = "walking",
  output_dir = "sensitivity_analysis/no_contact_2_years"
)

# NO CHRONIC PAIN AT BASELINE ----
coxph_no_chr_p <- readRDS(file.path(model_dir, "no_chronic_pain_baseline", rds))
hunt_no_chr_p <- hunt_valid[chronic_pain == 0]
hunt_no_chr_p[, c("work_leis_limit", "pain_nolimit") := NULL]
estimates.cox(
  data = hunt_no_chr_p,
  model = coxph_no_chr_p,
  exposure = "walking",
  output_dir = "sensitivity_analysis/no_chronic_pain_baseline"
)

# NO RECENT PAIN ----
coxph_pain_l4w <- readRDS(file.path(model_dir, "no_recent_pain", rds))
hunt_pain_l4w <- hunt_valid[pain_l4w <= 3]
estimates.cox(
  data = hunt_pain_l4w,
  model = coxph_pain_l4w,
  exposure = "walking",
  output_dir = "sensitivity_analysis/no_recent_pain"
)

# NO POOR HEALTH STATUS ----
coxph_health_status <- readRDS(file.path(model_dir, "health_status", rds))
hunt_health_status <- hunt_valid[health_status >= 2]
estimates.cox(
  data = hunt_pain_l4w,
  model = coxph_pain_l4w,
  exposure = "walking",
  output_dir = "sensitivity_analysis/health_status"
)

# NO POOR HEALTH STATUS ----
coxph_chr_dis <- readRDS(file.path(model_dir, "no_chronic_disease", rds))
hunt_chr_dis <- hunt_valid[n_chronic_disease == 0]
estimates.cox(
  data = hunt_pain_l4w,
  model = coxph_pain_l4w,
  exposure = "walking",
  output_dir = "sensitivity_analysis/no_chronic_disease"
)

# >= 4 VALID DAYS OF ACCELEROMETRY ----
coxph_acc_4d <- readRDS(file.path(model_dir, "accelerometer_4_valid_days", rds))
hunt_acc_4d <- hunt_valid[n_valid_d >= 4]
estimates.cox(
  data = hunt_acc_4d,
  model = coxph_acc_4d,
  exposure = "walking",
  output_dir = "sensitivity_analysis/accelerometer_4_valid_days"
)