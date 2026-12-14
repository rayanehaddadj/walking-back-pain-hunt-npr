# INITIALIZATION ----
library(data.table)

baseline_df <- readRDS("data/cleaned_data/hunt_baseline.RDS")
acc_df <- readRDS("data/cleaned_data/hunt_accelerometer.RDS")
msk_df <- readRDS("data/cleaned_data/specialist_care.RDS")
censoring_df <- readRDS("data/cleaned_data/censoring.RDS")

# MERGE DATA ----
hunt_df <- acc_df[baseline_df, on = "id"]
censoring_merge <- censoring_df[hunt_df, on = "id"]

# PREPARE DATASETS FOR ANALYSIS -----
msk_df[baseline_df, part_date := part_date, on = "id"]
msk_df[censoring_df, obs_end := obs_end, on = "id"]
msk_df[contact_date > part_date & contact_date <= obs_end, valid_contact := 1]
msk_df[, diff_part := contact_date - part_date]
setorder(msk_df, contact_date)
first_contact <- msk_df[valid_contact == 1, .SD[1], by = "id"]
event_merge <- rbind(censoring_df, first_contact, fill = TRUE)
event_merge[
  ,
  event_date := fcase(
    event == 1, contact_date,
    default = obs_end
  )
]
setorder(event_merge, id, event_date, -event)

# first event
first_event <- event_merge[, .SD[1], by = "id"]
hunt_df[
  first_event, 
  `:=` (first_event = event, first_event_date = event_date), 
  on = "id"
]
hunt_df[, first_event_fu := first_event_date - part_date]
hunt_df[, age_fu := age_t0 + first_event_fu / 365.25]

# first event back pain as main reason
first_event_main <- event_merge[
  event == 0| kodenr == 11 | kodenr == 12,
  .SD[1], 
  by = "id"
]
hunt_df[
  first_event_main, 
  `:=` (first_event_main = event, first_event_date_main = event_date), 
  on = "id"
]
hunt_df[, first_event_fu_main := first_event_date_main - part_date]
hunt_df[, age_fu_main := age_t0 + first_event_fu_main / 365.25]

# number of contact
contact_df <- msk_df[
  valid_contact == 1,
  length(unique(na.omit(nokkel))),
  by = "id"
]
hunt_df[contact_df, n_contact := V1, on = "id"]
hunt_df[is.na(n_contact), n_contact := 0]

# number of contact back pain as main reason
contact_df_main_reason <- msk_df[
  valid_contact == 1 & kodenr == 11 | kodenr == 12,
  length(unique(na.omit(nokkel))),
  by = "id"
]
hunt_df[contact_df_main_reason, n_contact_main := V1, on = "id"]
hunt_df[is.na(n_contact_main), n_contact_main := 0]

# no contact +/- 1-year around baseline
contact_2y <- msk_df[diff_part >= -365.25 & diff_part <= 365.25, unique(id)]
hunt_df[
  ,
  no_contact_2y := fcase(
    !id %in% contact_2y, 1,
    default = 0
  )
]

# follow-up time
hunt_df[censoring_df, obs_end := obs_end, on = "id"]
hunt_df[part_hunt4 == 1, followup_d := as.numeric(obs_end - part_date)]
hunt_df[, followup_y := followup_d / 365.25]

# inclusion criteria
criteria <- c("valid_acc", "compl_cov", "pain_criteria")
hunt_df[
  , 
  analysis := fcase(
    rowSums(.SD == 1) == length(criteria), 1,
    default = 0
  ),
  .SDcols = criteria
]

# create quarters of walking volume
hunt_df[
  analysis == 1,
  walk_qrt := factor(cut(
    walking,
    breaks = quantile(walking, probs = seq(0, 1, 0.25)),
    include.lowest = TRUE,
    labels = paste0("quarter_", 1:4)
  ))
]

# SAVE DATA ----
saveRDS(hunt_df, "data/cleaned_data/data_for_analysis.RDS")