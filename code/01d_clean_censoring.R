# INITIALIZATION ----
library(data.table)

censoring_df <- fread("data/raw_data/censoring/2021_54100 export 1578, data nb.csv")

# CLEAN DATA ----
# id
censoring_df[, id := `SSBID@111799`]

# register status
censoring_df[
  ,
  register_status := fcase(
    RegisterStatus == 1, "Resident",
    RegisterStatus == 3, "Moved out",
    RegisterStatus == 5, "Dead"
  )
]

# end of observation
censoring_df[, M_DeathDat_date := as.IDate(M_DeathDat, format = "%m/%d/%Y")]
censoring_df[, M_DeathDat_date := as.IDate(update(M_DeathDat_date, mday = 15))]
censoring_df[
  ,
  obs_end := fcase(
    RegisterStatus == 5 & M_DeathDat_date <= as.IDate("2024-08-15"), M_DeathDat_date,
    default = as.IDate("2024-08-15")
  )
]

# event variable
censoring_df[, event := 0]

# SAVE DATA ----
saveRDS(censoring_df, "data/cleaned_data/censoring.RDS")