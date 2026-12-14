# load libraries
library(data.table)
library(table1)
library(gtsummary)
library(gt)

# load data 
hunt_df <- readRDS("data/cleaned_data/data_for_analysis.RDS")
hunt_valid <- hunt_df[analysis == 1]

# LABEL VARIABLES ----
hunt_valid[
  , 
  contact := factor(fcase(
    n_contact > 0, 1,
    default = 0
  ), label = c("No", "Yes"))
]
label(hunt_valid$id) <- "Participants"
label(hunt_valid$age_t0) <- "Age"
label(hunt_valid$education) <- "Education"
label(hunt_valid$work_status) <- "Employment status"
label(hunt_valid$income) <- "Yearly household income"
label(hunt_valid$smoking) <- "Smoking status"
label(hunt_valid$depression) <- "Depression"
label(hunt_valid$walking) <- "Daily walking"
label(hunt_valid$n_valid_d) <- "Valid days of accelerometry"

# TABLE 1 ----
# set language
theme_gtsummary_language(language = "en", big.mark = "")

# create table 1
table1 <- 
  tbl_summary(
    hunt_valid, 
    include = c(
      id,
      sex,
      age_t0,
      education,
      work_status,
      income,
      smoking,
      depression,
      n_valid_d
    ),
    value = c(sex ~ "Female", work_status ~ "Employed"),
    label = c(sex ~ "Female", work_status ~ "Employed"),
    type = c(id, n_valid_d) ~ "continuous",
    statistic = list(
      all_continuous() ~ "{mean} ({sd})", 
      all_categorical() ~ "{n} ({p})",
      id ~ "{N_obs}" # keep last, overwrite otherwise
    ),
    digits = c(
      all_continuous() ~ 1, 
      all_categorical() ~ c(0,1), 
      id ~ 0 # keep last, overwrite otherwise
    ),
    by = walk_qrt
  ) %>%
  add_overall() %>% 
  modify_header(all_stat_cols() ~ "{level}") %>%
  modify_spanning_header(c(stat_1, stat_2) ~ "**Daily walking volume**") %>%
  add_stat_label(
    label = c(
      all_continuous() ~ "mean (SD)", 
      all_categorical() ~ "n (%)",
      id ~ "n" # keep last, overwrite otherwise
    )
  ) %>% 
  modify_column_alignment(columns = everything(), align = "left")

# save table1
if (file.exists("outputs/descriptives/table1_raw.docx")) {
    file.remove("outputs/descriptives/table1_raw.docx")
} 
table1 <- as_gt(table1)
gtsave(table1, filename = "outputs/descriptives/table1_raw.docx")

# INCLUDED VS NON-INCLUDED PARTICIPANTS
table_suppl <- 
  tbl_summary(
    hunt_df[part_hunt4 == 1], 
    include = c(
      id,
      sex,
      age_t0,
      education,
      income,
      work_status,
      smoking,
      depression
    ),
    value = c(sex ~ "Female"),
    label = c(sex ~ "Female"),
    type = c(id ~ "continuous", depression ~ "categorical"),
    statistic = list(
      all_continuous() ~ "{mean} ({sd})", 
      all_categorical() ~ "{n} ({p})",
      id ~ "{N_obs}" # keep last, overwrite otherwise
    ),
    digits = c(
      all_continuous() ~ 1, 
      all_categorical() ~ c(0,1), 
      c(id) ~ 0 # keep last, overwrite otherwise
    ),
    by = analysis,
    missing = "no"
  ) %>%
  add_p(
    test = c(
      all_continuous() ~ "t.test",
      all_categorical() ~ "chisq.test.no.correct"
    ),
    label_style_number(digits = 4)
  ) %>%
  add_overall() %>%
  modify_header(all_stat_cols() ~ "{level}") %>%
  modify_spanning_header(c(stat_1, stat_2) ~ "**Included in study**") %>%
  add_stat_label(
    label = c(
      all_continuous() ~ "mean (SD)", 
      all_categorical() ~ "n (%)",
      id ~ "n" # keep last, overwrite otherwise
    )
  ) %>% 
  modify_column_alignment(columns = everything(), align = "left")

# save table
if (file.exists("outputs/descriptives/table_supplementary_raw.docx")) {
  file.remove("outputs/descriptives/table_supplementary_raw.docx")
} 
table_suppl <- as_gt(table_suppl)
gtsave(table_suppl, filename = "outputs/descriptives/table_supplementary_raw.docx")
