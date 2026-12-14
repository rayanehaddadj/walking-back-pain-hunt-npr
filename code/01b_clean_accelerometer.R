# INITIALIZATION ----
# load library
library(data.table)

# load data
acc_df <- fread("data/raw_data/hunt/2023-11-29_111799_Data.csv")

# id
acc_df[, id := `SSBID@111799`]

# WEAR TIME ----
# convert to min
acc_df[
  , 
  sub(
    "@NT4ActMX", 
    "_min", 
    grep("^(?!.*Part).*NT4ActM", names(acc_df), perl = TRUE, value = TRUE)
  ) := 
    lapply(.SD, function(x) x / 60),
  .SDcols = grep("^(?!.*Part).*NT4ActM", names(acc_df), perl = TRUE)
]

# raw wear time and number of valid days
for (i in 1:7){
  acc_df[
    ,
    paste0("wt_D", i, "_raw") := rowSums(.SD), 
    .SDcols = grep(
      paste0("(?<!Walk)TmD", i, "_min"), 
      names(acc_df), 
      perl = TRUE
    )
  ]
}
acc_df[
  , 
  n_valid_d_raw := 
    rowSums(acc_df[, paste0("wt_D", 1:7, "_raw")] == 1440, na.rm = TRUE)
]

for (i in 1:7){
  col_to_check <- grep(
    paste0("(Ly|Sit|Stand|Walk)TmD", i, "_min"), 
    names(acc_df), 
    value = TRUE
  )
  acc_df[
    ,
    cond0 := rowSums(.SD <= 0 | is.na(.SD), na.rm=T),
    .SDcols = col_to_check
  ]
  for (j in grep(paste0("TmD", i, "_min"), names(acc_df), value=T)){
    acc_df[cond0 == 0, sub("min", "clean", j) := get(j)]
  }
  acc_df[, cond0 := NULL]  
}

# corrected wear time and number of valid days
for (i in 1:7){
  acc_df[
    ,
    paste0("wt_D", i) := rowSums(.SD), 
    .SDcols = grep(
      paste0("(?<!Walk)TmD", i, "_clean"), 
      names(acc_df), 
      perl = TRUE
    )
  ]
}
acc_df[
  ,
  n_valid_d := rowSums(acc_df[, paste0("wt_D", 1:7)] == 1440, na.rm = TRUE)
]

# valid accelerometer data
acc_df[
  ,
  valid_acc := fcase(
    n_valid_d > 0, 1,
    default = 0
  )
]

# SEDENTARY BEHAVIOURS ----
# lying Down
acc_df[
  ,
  lying := rowMeans(.SD, na.rm = TRUE),
  .SDcols = grep("^Ly.*clean$", names(acc_df))
]

# sitting
acc_df[
  ,
  sitting := rowMeans(.SD, na.rm = TRUE),
  .SDcols = grep("^Sit.*clean$", names(acc_df))
]

# standing
acc_df[
  ,
  standing := rowMeans(.SD, na.rm = TRUE),
  .SDcols = grep("^Stand.*clean$", names(acc_df))
]

# sedentary Time
acc_df[, sed_time := lying + sitting + standing]

# PHYSICAL ACTIVITY ----
# slow Walking
acc_df[
  ,
  walk1 := rowMeans(.SD, na.rm = TRUE),
  .SDcols = grep("^Walk1.*clean$", names(acc_df))
]

# moderate Walking
acc_df[
  ,
  walk2 := rowMeans(.SD, na.rm = TRUE),
  .SDcols = grep("^Walk2.*clean$", names(acc_df))
]

# brisk Walking
acc_df[
  ,
  walk3 := rowMeans(.SD, na.rm = TRUE),
  .SDcols = grep("^Walk3.*clean$", names(acc_df))
]

# total Walking
acc_df[
  ,
  walking := rowMeans(.SD, na.rm = TRUE),
  .SDcols = grep("^WalkTmD.*clean$", names(acc_df))
]

# running
acc_df[
  ,
  running := rowMeans(.SD, na.rm = TRUE),
  .SDcols = grep("^Run.*clean$", names(acc_df))
]

# cycling
acc_df[
  ,
  cycling := rowMeans(.SD, na.rm = TRUE),
  .SDcols = grep("^Cycl.*clean$", names(acc_df))
]

# lpa
acc_df[, lpa := walk1]

# mvpa
acc_df[, mvpa := walk2 + walk3 + running + cycling]

# total PA
acc_df[, pa := walking + running + cycling]

# remove daily data
acc_df[, grep("Sex|BirthYear|@|TmD|wt", names(acc_df)) := NULL]

# SAVE DATA ----
saveRDS(acc_df, "data/cleaned_data/hunt_accelerometer.RDS")