Sys.setenv("RICU_CONFIG_PATH" = normalizePath("config"))
source("ricu-helpers.R")
library(ricu)
library(data.table)
library(comorbidity)

src <- "mimic_demo"   # change to "miiv" once you have access

# Treatment: BMI
bmi_var <- if (src == "miiv") "bmi_omr" else "bmi"
dat <- load_concepts(bmi_var, src)
dat <- dat[get(bmi_var) > 18.5]

# Sex, age, admission type
dat <- merge(dat, load_concepts(c("sex", "age", "adm"), src))
dat[, sex := as.integer(sex == "Male")]

# Charlson index from ICD-9 diagnosis codes (comorbidity package, Quan mapping)
idv <- id_vars(dat)
dx <- load_id("diagnoses_icd", src, id_var = idv, cols = "icd9_code")
cm <- comorbidity(as.data.frame(dx), id = idv, code = "icd9_code",
                  map = "charlson_icd9_quan", assign0 = TRUE)
ch <- data.table(cm[[idv]], score(cm, weights = "charlson", assign0 = TRUE))
setnames(ch, c(idv, "charlson"))
ch <- as_id_tbl(ch, id_vars = idv)
dat <- merge(dat, ch, all.x = TRUE)

# Insurance (from the admissions table)
ins <- load_id("admissions", src, id_var = idv, cols = "insurance")
dat <- merge(dat, ins, all.x = TRUE)

# SOFA at hour 12
sf <- load_concepts("sofa", src, explicit_wins = hours(12L))
sf[, c(index_var(sf)) := NULL]
dat <- merge(dat, sf, all.x = TRUE)

# Outcome: death
dod <- load_concepts("death", src)
dod <- dod[, c(id_vars(dod), "death"), with = FALSE]
dod[, death := as.integer(death)]
dat <- merge(dat, dod, all.x = TRUE)

# Fill missing values (as in the class vignette)
dat[is.na(sofa), sofa := 0]
dat[is.na(charlson), charlson := 0]
dat[is.na(age), age := 65]
dat[is.na(death), death := 0]

# Final columns
dat[, X_bmi := as.integer(get(bmi_var) > 25)]
setnames(dat, c("death", "sofa", "age", "sex", "charlson"),
         c("Y_death", "Z_sofa", "Z_age", "Z_sex", "Z_charlson"))

dat <- as.data.table(as.data.frame(dat))
dat <- dat[, .(X_bmi, Z_sex, Z_charlson, Z_age, Z_sofa, adm, insurance, Y_death)]

dim(dat)
table(dat$insurance, dat$X_bmi)