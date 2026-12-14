# INITIALIZATION ----
# load library
library(data.table)

# load data
som_act <- fread("data/raw_data/npr/SOMaktivitet.csv")
som_code <- fread("data/raw_data/npr/SOMkoder.csv")
avt_act <- fread("data/raw_data/npr/AVTaktivitet.csv")
avt_code <- fread("data/raw_data/npr/AVTkoder.csv")
phv_act <- fread("data/raw_data/npr/PHVaktivitet.csv")
phv_code <- fread("data/raw_data/npr/PHVkoder.csv")
phbu_act <- fread("data/raw_data/npr/PHBUaktivitet.csv")
phbu_code <- fread("data/raw_data/npr/PHBUkoder.csv")

# MERGE DATA SOURCES ----
# join act and code df
som_join <- som_code[som_act, on = "nokkel"]
avt_join <- avt_code[avt_act, on = "nokkel"]
phv_join <- phv_code[phv_act, on = "nokkel"]
phbu_join <- phbu_code[phbu_act, on = "nokkel"]

# merge all data
npr_df <- rbind(som_join, avt_join, phv_join, phbu_join, fill = TRUE)

# CLEAN DATA ----
# id
npr_df[, id := lopenr]

# event date
npr_df[, date_chr := paste0(innaar_mnd, "-15")]
npr_df[, contact_date := as.IDate(date_chr, "%Y-%m-%d")]

# event
npr_df[, event := 1]

# keep only relevant icd code
msk_df <- npr_df[grep("M[45-54]", kodeverdi)]

# add number of specialists?

# SAVE DATA ----
saveRDS(msk_df, "data/cleaned_data/specialist_care.RDS")