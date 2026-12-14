# INITIALIZATION ----
library(data.table)
library(lubridate)

baseline_df <- fread("data/raw_data/hunt/2022-09-14_2021_54100_SSBlnr_HUNTData.csv")
names(baseline_df) <- sub("@", "_", names(baseline_df))

# PARTICIPATION VARIABLES ----
baseline_df[, id := w22_0549_lopenr_person]
baseline_df[, part_hunt4 := Part_NT4BLQ1]
baseline_df[, PartDat_date := as.IDate(PartDat_NT4BLM, format = "%m/%d/%Y")]
baseline_df[, part_date := update(PartDat_date, mday = 15)]

# COVARIATES ----
# age
baseline_df[, age_t0 := PartAg_NT4BLQ1]

# sex
baseline_df[
  ,
  sex := factor(
    Sex, 
    levels = 0:1,
    labels = c("Female", "Male")
  )
]

# education
baseline_df[
  , 
  education := factor(
    Educ_NT4BLQ1,
    levels = 1:6,
    labels = c(
      "Primary school", 
      "1-2y of academic/vocational school",
      "3y of academic/vocational school",
      "3-4y of academic/vocational school",
      "University <4y", "University ≥4 y"
    )
  )
]

# employment status
baseline_df[
  , 
  work_status := factor(
    WorCu_NT4BLI, 
    levels = 1:0, 
    labels = c("Employed", "Non-employed")
  )
]

# income
baseline_df[
  ,
  income := factor(
    IncoTot_NT4BLQ1,
    levels = 1:5,
    labels = c(
      "<25 000 USD",
      "25 000-45 000 USD",
      "45 100-75 000 USD",
      "75 100-100 000 USD",
      ">100 000 USD"
    )
  )
]

# smoking status
baseline_df[
  , 
  smoking := factor(
    fcase(
      SmoStat_NT4BLQ1 == 0,         "Never smoker",
      SmoStat_NT4BLQ1 %in% c(1, 4), "Former smoker",
      SmoStat_NT4BLQ1 %in% c(2, 3), "Current smoker"), 
    levels = c("Never smoker", "Former smoker", "Current smoker")
  )
]

# depression
baseline_df[
  ,
  hads_dep := 
    HADSEnjoy_NT4BLQ2 + 
    HADSLaugh_NT4BLQ2 +
    HADSHappy_NT4BLQ2 +
    HADSSlow_NT4BLQ2 + 
    HADSLook_NT4BLQ2 +
    HADSOpti_NT4BLQ2 +
    HADSMedia_NT4BLQ2
]
baseline_df[
  , 
  depression := cut(
    hads_dep, 
    breaks = c(0, 7, 21),
    right = FALSE,
    include.lowest = TRUE, 
    labels = c("No", "Yes")
  )
]

# missing covariates
cov_list <- c(
  "age_t0",
  "sex",
  "education",
  "work_status",
  "income",
  "smoking",
  "depression"
)
baseline_df[
  ,
  compl_cov := fcase(
    complete.cases(.SD), 1,
    default = 0
  ),
  .SDcols = cov_list]

# PAIN VARIABLES ----
# chronic msk pain at baseline
baseline_df[, chronic_pain := MSPaLY_NT4BLQ2]

# chronic lbp at baseline
baseline_df[
  ,
  lbp := fcase(
    !is.na(chronic_pain) & is.na(MSPaLum_NT4BLQ2), 0,
    MSPaLum_NT4BLQ2 == 1,                          1
  )
]

# chronic neck pain at baseline
baseline_df[
  ,
  neck_pain := fcase(
    !is.na(chronic_pain) & is.na(MSPaNec_NT4BLQ2), 0,
    MSPaNec_NT4BLQ2 == 1,                          1
  )
]

# leisure time and occupational limitations
baseline_df[
  ,
  work_leis_limit := fcase(
    MSPaLeiLim_NT4BLQ2 == 1 | MSPaWorLim_NT4BLQ2 == 1, 1,
    MSPaLeiLim_NT4BLQ2 == 0 & MSPaWorLim_NT4BLQ2 == 0, 0
  )
]

# chronic low back or neck pain without limitations
baseline_df[
  ,
  pain_nolimit := fcase(
    (lbp == 1 | neck_pain == 1) & work_leis_limit == 0, 1,
    (lbp == 1 | neck_pain == 1) & work_leis_limit == 1, 0
  )
]

# pain criteria
baseline_df[(lbp == 0 & neck_pain == 0)| pain_nolimit == 1, pain_criteria := 1]

# pain 4 last weeks
baseline_df[, pain_l4w := MSPaChrL4W_NT4BLQ1]

# OTHER HEALTH VARIABLES ----
# health status
baseline_df[, health_status := Healt_NT4BLQ1]

# history of diabetes/cancer/cvd
disease_list <- c(
  "DiaEv_NT4BLQ1",
  "CaEv_NT4BLQ1",
  "CarAngEv_NT4BLQ1",
  "CarInfEv_NT4BLQ1",
  "CarFaiEv_NT4BLQ1",
  "CarAtrFibrEv_NT4BLQ1",
  "ApoplEv_NT4BLQ1"
)
baseline_df[, n_chronic_disease := rowSums(.SD), .SDcols = disease_list]

# hospitalization last 12 months /// NOT AVAILABLE IN DATA
# baseline_df[, hosp_12m := HospLY_NT4BLQ1]

# REMOVE RAW DATA ----
baseline_df[, grep("lopenr|[A-Z]|lbp_nolimit", names(baseline_df)) := NULL]

# SAVE DATA ----
saveRDS(baseline_df, "data/cleaned_data/hunt_baseline.RDS")