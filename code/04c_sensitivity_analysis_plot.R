# title: 04c_sensitivity_analysis_plot.R
# author: Rayane Haddadj
# year: 2026

# INITIALIZATION ----
library(data.table)

source("code/00b_functions_analysis.R")

estimates_dir <- file.path("outputs", "models", "sensitivity_analysis")
rds <- "estimates.RDS"

# BACK PAIN AS MAIN REASON OF CONTACT ----
coxph_main_reason <- readRDS(file.path(estimates_dir, "back_pain_main_reason", rds))
plot.estimates(
  data = coxph_main_reason,
  exposure = "walking",
  x_title = "Daily walking",
  y_title = "Hazard ratio",
  output_dir = "sensitivity_analysis",
  file_name = "back_pain_main_reason"
)

# NO CONTACT +/- 1-YEAR AROUND BASELINE ----
coxph_contact_2y <- readRDS(file.path(estimates_dir, "no_contact_2_years", rds))
plot.estimates(
  data = coxph_contact_2y,
  exposure = "walking",
  x_title = "Daily walking",
  y_title = "Hazard ratio",
  output_dir = "sensitivity_analysis",
  file_name = "no_contact_2_years"
)

# NO CHRONIC PAIN AT BASELINE ----
coxph_no_lbp <- readRDS(file.path(estimates_dir, "no_chronic_pain_baseline", rds))
plot.estimates(
  data = coxph_no_lbp,
  exposure = "walking",
  x_title = "Daily walking",
  y_title = "Hazard ratio",
  output_dir = "sensitivity_analysis",
  file_name = "no_chronic_pain_baseline"
)

# NO RECENT PAIN ----
coxph_pain_l4w <- readRDS(file.path(estimates_dir, "no_recent_pain", rds))
plot.estimates(
  data = coxph_pain_l4w,
  exposure = "walking",
  x_title = "Daily walking",
  y_title = "Hazard ratio",
  output_dir = "sensitivity_analysis",
  file_name = "no_recent_pain"
)

# NO POOR HEALTH STATUS ----
coxph_health_status <- readRDS(file.path(estimates_dir, "health_status", rds))
plot.estimates(
  data = coxph_health_status,
  exposure = "walking",
  x_title = "Daily walking",
  y_title = "Hazard ratio",
  output_dir = "sensitivity_analysis",
  file_name = "health_status"
)

# NO HISTORY OF DIABETES/CANCER/CVD ----
coxph_chr_dis <- readRDS(file.path(estimates_dir, "no_chronic_disease", rds))
plot.estimates(
  data = coxph_chr_dis,
  exposure = "walking",
  x_title = "Daily walking",
  y_title = "Hazard ratio",
  output_dir = "sensitivity_analysis",
  file_name = "no_chronic_disease"
)

# >= 4 VALID DAYS OF ACCELEROMETRY ----
coxph_acc_4d <- readRDS(file.path(estimates_dir, "accelerometer_4_valid_days", rds))
plot.estimates(
  data = coxph_acc_4d,
  exposure = "walking",
  x_title = "Daily walking",
  y_title = "Hazard ratio",
  output_dir = "sensitivity_analysis",
  file_name = "accelerometer_4_valid_days"
)