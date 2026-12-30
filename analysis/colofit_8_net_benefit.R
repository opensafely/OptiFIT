#COLOFIT OpenSafely External validation script for Net Benefit and impact on urgent cancer referrals -----
library(rms)
library(data.table)
library(survival)
library(xtable)
library(graphics)
library(here)
dir.create("output/cf8", recursive = TRUE, showWarnings = FALSE)

##Custom functions ----

ci.colbind <- function(dt, or, x, y, newvar, dp = 2, sep = "-"){
  dt[, (newvar) := paste0(format(round(get(or), digits = dp), nsmall = dp, trim = T), 
                          " (", 
                          format(round(get(x), digits = dp), nsmall = dp, trim = T), 
                          sep,
                          format(round(get(y), digits = dp), nsmall = dp, trim = T), 
                          ")")]
  dt[, c(or, x, y) := NULL]
}


#Import data ----
colofit <-readRDS("output/colofit_filtered.rds")
colofit<-as.data.table(colofit)

#Apply the algorithm ----

colofit[, bz := -0.6592014]
colofit[,a := 1.6685765*(age/100)^3 -13.9435406*(age/100)^3 * log(age/100)]
colofit[,f := -1.9965475*(fit_value/100)^(-0.5) - 0.2657153*(fit_value/100)^(-0.5)*log(fit_value/100)]
colofit[,p :=  0.9208493 *log(plt/100)]
colofit[,m := -3.9007829 * (mcv/100)]
colofit[,s := 0.4543275 *(sex == 1)]
colofit[,lp := a+f+p+m+s]
colofit[,colofit_surv_predict := 1 - exp(bz)^exp(a+f+p+m+s)]

var.names <- c("year", "sex",  "agecat", "eth", "imd", "reg")


# Net Benefit and impact on urgent cancer referrals 
# Kaplan Meier table for FIT 10 -----
## KM building ----
fit10km <- survfit(Surv(time = fu_days, event = crc_1y) ~ fit10, data = colofit, id = id)
fit10km_year <- survfit(Surv(time = fu_days, event = crc_1y) ~ fit10 + year, data = colofit, id = id)
fit10km_sex <- survfit(Surv(time = fu_days, event = crc_1y) ~ fit10 + sex, data = colofit, id = id)
fit10km_age <- survfit(Surv(time = fu_days, event = crc_1y) ~ fit10 + agecat, data = colofit, id = id)
fit10km_eth <- survfit(Surv(time = fu_days, event = crc_1y) ~ fit10 + eth, data = colofit, id = id)
fit10km_imd <- survfit(Surv(time = fu_days, event = crc_1y) ~ fit10 + imd, data = colofit, id = id)
fit10km_reg <- survfit(Surv(time = fu_days, event = crc_1y) ~ fit10 + reg, data = colofit, id = id)


kmperf <- summary(survfit(Surv(time = fu_days, event = crc_1y) ~  1, data = colofit, id = id), time = 365)$surv

# Kaplein_meier predicted at 365 days 
# overall
sumkm <- summary(fit10km, time = 365)
fitperf <- cbind(as.data.table(sumkm$strata), sumkm$surv)
setnames(fitperf, "V1", "fit10")
setnames(fitperf, "V2", "crc_free")
fitperf[, fit10 := sub(".*=", "", fit10)]
#fitperf[, fit10 := as.factor(fit10)]
fitperf <- dcast(fitperf, ... ~ fit10, value.var = "crc_free")
setnames(fitperf, ".", "Demographic")
fitperf[Demographic == ".", Demographic := "Overall"]
fitperf_overall <- fitperf

#year
sumkm_year <- summary(fit10km_year, time = 365)
fitperf_year <- cbind(as.data.table(sumkm_year$strata), sumkm_year$surv)
fitperf_year[, fit10 := sub(",.*", "", sub(".*fit10=", "", V1))]
fitperf_year[, year := sub(".*year=", "", V1)]
fitperf_year[, V1 := NULL]
setnames(fitperf_year, "V2", "crc_free")
setcolorder(fitperf_year, c("fit10", "year", "crc_free"))
fitperf_year[, year := factor(
  year,
  levels = c("2019", "2020", "2021", "2022", "2023", "2024")
)]
fitperf_year <- dcast(fitperf_year, year ~ fit10, value.var = "crc_free")

#sex
sumkm_sex <- summary(fit10km_sex, time = 365)
fitperf_sex <- cbind(as.data.table(sumkm_sex$strata), sumkm_sex$surv)
fitperf_sex[, fit10 := sub(",.*", "", sub(".*fit10=", "", V1))]
fitperf_sex[, sex := sub(" +$", "", sub(".*sex=", "", V1))]
fitperf_sex[, V1 := NULL]
setnames(fitperf_sex, "V2", "crc_free")
setcolorder(fitperf_sex, c("fit10", "sex", "crc_free"))
fitperf_sex[, sex := factor(
  sex,
  levels = c("female", "male"),
  labels = c("Female", "Male")
)]
fitperf_sex <- dcast(fitperf_sex, sex ~ fit10, value.var = "crc_free")

#age
sumkm_age <- summary(fit10km_age, time = 365)
fitperf_age <- cbind(as.data.table(sumkm_age$strata), sumkm_age$surv)
fitperf_age[, fit10 := sub(",.*", "", sub(".*fit10=", "", V1))]
fitperf_age[, age := sub(" +$", "", sub(".*agecat=", "", V1))]
fitperf_age[, V1 := NULL]
setnames(fitperf_age, "V2", "crc_free")
setcolorder(fitperf_age, c("fit10", "age", "crc_free"))
fitperf_age[, age := factor(
  age,
  levels = c("18-39", "40-49", "50-59", "60-69", "70-79", ">=80")
)]
fitperf_age <- dcast(fitperf_age, age ~ fit10, value.var = "crc_free")


#Ethnicity
sumkm_eth <- summary(fit10km_eth, time = 365)
fitperf_eth <- cbind(as.data.table(sumkm_eth$strata), sumkm_eth$surv)
fitperf_eth[, fit10 := sub(",.*", "", sub(".*fit10=", "", V1))]
fitperf_eth[, eth := sub(" +$", "", sub(".*eth=", "", V1))]
fitperf_eth[, V1 := NULL]
setnames(fitperf_eth, "V2", "crc_free")
setcolorder(fitperf_eth, c("fit10", "eth", "crc_free"))
fitperf_eth[, eth := factor(
  eth,
  levels = c("White", "Mixed", "Asian", "Black", "Others", "Unavailable")
)]
fitperf_eth <- dcast(fitperf_eth, eth ~ fit10, value.var = "crc_free")


#IMD
sumkm_imd <- summary(fit10km_imd, time = 365)
fitperf_imd <- cbind(as.data.table(sumkm_imd$strata), sumkm_imd$surv)
fitperf_imd[, fit10 := sub(",.*", "", sub(".*fit10=", "", V1))]
fitperf_imd[, imd := sub(" +$", "", sub(".*imd=", "", V1))]
fitperf_imd[, V1 := NULL]
setnames(fitperf_imd, "V2", "crc_free")
setcolorder(fitperf_imd, c("fit10", "imd", "crc_free"))
fitperf_imd[, imd := factor(
  imd,
  levels = c(
    "1 (most deprived)",
    "2",
    "3",
    "4",
    "5 (least deprived)",
    "unknown"
  ),
  labels = c(
    "IMD 1 (Most deprived)",
    "IMD 2",
    "IMD 3",
    "IMD 4",
    "IMD 5 (Least deprived)",
    "IMD Unknown"
  )
)]
fitperf_imd <- dcast(fitperf_imd, imd ~ fit10, value.var = "crc_free")

#Region
sumkm_reg <- summary(fit10km_reg, time = 365)
fitperf_reg <- cbind(as.data.table(sumkm_reg$strata), sumkm_reg$surv)
fitperf_reg[, fit10 := sub(",.*", "", sub(".*fit10=", "", V1))]
fitperf_reg[, reg := sub(" +$", "", sub(".*reg=", "", V1))]
fitperf_reg[, V1 := NULL]
setnames(fitperf_reg, "V2", "crc_free")
setcolorder(fitperf_reg, c("fit10", "reg", "crc_free"))
fitperf_reg[, reg := factor(
  reg,
  levels = c(
    "East",
    "East Midlands",
    "London",
    "North West",
    "South East",
    "South West",
    "Yorkshire and The Humber"
  )
)]
fitperf_reg <- dcast(fitperf_reg, reg ~ fit10, value.var = "crc_free")


kmfit <- rbind(fitperf_overall, fitperf_year, fitperf_sex, fitperf_age, fitperf_eth, fitperf_imd, fitperf_reg,
               use.names = F)
setnames(kmfit, c("FALSE", "TRUE"), c("CRC Free FIT<10", "CRC Free FIT>=10"))

## Check level order match ----
kmfit[, .N, keyby = Demographic]
colofit[, .N, keyby = year]
colofit[, .N, keyby = sex]
colofit[, .N, keyby = agecat]
colofit[, .N, keyby = eth]
colofit[, .N, keyby = imd]
colofit[, .N, keyby = reg]

## Put into table ----
kmfit[Demographic == "Overall",test_pos_rate := colofit[fit10 == TRUE, .N]/colofit[, .N]]

# Year
kmfit[Demographic == "2019",test_pos_rate := colofit[fit10 == 1 & year == "2019", .N]/colofit[year == "2019", .N]]
kmfit[Demographic == "2020",test_pos_rate := colofit[fit10 == 1 & year == "2020", .N]/colofit[year == "2020", .N]]
kmfit[Demographic == "2021",test_pos_rate := colofit[fit10 == 1 & year == "2021", .N]/colofit[year == "2021", .N]]
kmfit[Demographic == "2022",test_pos_rate := colofit[fit10 == 1 & year == "2022", .N]/colofit[year == "2022", .N]]
kmfit[Demographic == "2023",test_pos_rate := colofit[fit10 == 1 & year == "2023", .N]/colofit[year == "2023", .N]]
kmfit[Demographic == "2024",test_pos_rate := colofit[fit10 == 1 & year == "2024", .N]/colofit[year == "2024", .N]]

# Sex
kmfit[Demographic == "Female",test_pos_rate := colofit[fit10 == 1 & sex == "female", .N]/colofit[sex == "female", .N]]
kmfit[Demographic == "Male",test_pos_rate := colofit[fit10 == 1 & sex == "male", .N]/colofit[sex == "male", .N]]

# Age
kmfit[Demographic == "18-39",test_pos_rate := colofit[fit10 == 1 & agecat == "18-39", .N]/colofit[agecat == "18-39", .N]]
kmfit[Demographic == "40-49",test_pos_rate := colofit[fit10 == 1 & agecat == "40-49", .N]/colofit[agecat == "40-49", .N]]
kmfit[Demographic == "50-59",test_pos_rate := colofit[fit10 == 1 & agecat == "50-59", .N]/colofit[agecat == "50-59", .N]]
kmfit[Demographic == "60-69",test_pos_rate := colofit[fit10 == 1 & agecat == "60-69", .N]/colofit[agecat == "60-69", .N]]
kmfit[Demographic == "70-79",test_pos_rate := colofit[fit10 == 1 & agecat == "70-79", .N]/colofit[agecat == "70-79", .N]]
kmfit[Demographic == ">=80",test_pos_rate := colofit[fit10 == 1 & agecat == ">=80", .N]/colofit[agecat == ">=80", .N]]

# Ethnicity
kmfit[Demographic == "White", test_pos_rate := colofit[fit10 == 1 & eth == "White", .N]/colofit[eth == "White", .N]]
kmfit[Demographic == "Mixed", test_pos_rate := colofit[fit10 == 1 & eth == "Mixed", .N]/colofit[eth == "Mixed", .N]]
kmfit[Demographic == "Asian", test_pos_rate := colofit[fit10 == 1 & eth == "Asian", .N]/colofit[eth == "Asian", .N]]
kmfit[Demographic == "Black", test_pos_rate := colofit[fit10 == 1 & eth == "Black", .N]/colofit[eth == "Black", .N]]
kmfit[Demographic == "Others", test_pos_rate := colofit[fit10 == 1 & eth == "Others", .N]/colofit[eth == "Others", .N]]
kmfit[Demographic == "Unavailable", test_pos_rate := colofit[fit10 == 1 & eth == "Unavailable", .N]/colofit[eth == "Unavailable", .N]]

# IMD
kmfit[Demographic == "IMD 1 (Most deprived)", test_pos_rate := colofit[fit10 == TRUE & imd == "1 (most deprived)", .N]/colofit[imd == "1 (most deprived)", .N]]
kmfit[Demographic == "IMD 2", test_pos_rate := colofit[fit10 == TRUE & imd == "2", .N]/colofit[imd == "2", .N]]
kmfit[Demographic == "IMD 3", test_pos_rate := colofit[fit10 == TRUE & imd == "3", .N]/colofit[imd == "3", .N]]
kmfit[Demographic == "IMD 4", test_pos_rate := colofit[fit10 == TRUE & imd == "4", .N]/colofit[imd == "4", .N]]
kmfit[Demographic == "IMD 5 (Least deprived)", test_pos_rate := colofit[fit10 == TRUE & imd == "5 (least deprived)", .N]/colofit[imd == "5 (least deprived)", .N]]
kmfit[Demographic == "IMD Unknown", test_pos_rate := colofit[fit10 == TRUE & imd == "unknown", .N]/colofit[imd == "unknown", .N]]

# Region
kmfit[Demographic == "East", test_pos_rate := colofit[fit10 == 1 & reg == "East", .N]/colofit[reg == "East", .N]]
kmfit[Demographic == "East Midlands", test_pos_rate := colofit[fit10 == 1 & reg == "East Midlands", .N]/colofit[reg == "East Midlands", .N]]
kmfit[Demographic == "London", test_pos_rate := colofit[fit10 == 1 & reg == "London", .N]/colofit[reg == "London", .N]]
kmfit[Demographic == "North West", test_pos_rate := colofit[fit10 == 1 & reg == "North West", .N]/colofit[reg == "North West", .N]]
kmfit[Demographic == "South East", test_pos_rate := colofit[fit10 == 1 & reg == "South East", .N]/colofit[reg == "South East", .N]]
kmfit[Demographic == "South West", test_pos_rate := colofit[fit10 == 1 & reg == "South West", .N]/colofit[reg == "South West", .N]]
kmfit[Demographic == "Yorkshire and The Humber", test_pos_rate := colofit[fit10 == 1 & reg == "Yorkshire and The Humber", .N]/colofit[reg == "Yorkshire and The Humber", .N]]


## Add overall crc free ----
kmfit[Demographic == "Overall", 
      crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~  1, data = colofit, id = id), time = 365)$surv]
kmfit[Demographic == "2019" |Demographic == "2020" | Demographic == "2021" | Demographic == "2022" | Demographic == "2023" |Demographic == "2024",
      crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~  year, data = colofit, id = id), time = 365)$surv]
kmfit[Demographic == "Female" | Demographic == "Male",  
      crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~  sex, data = colofit, id = id), time = 365)$surv]
kmfit[Demographic == "18-39" |Demographic == "40-49" | Demographic == "50-59" | Demographic == "60-69" | Demographic == "70-79" | Demographic == ">=80",
      crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~  agecat, data = colofit, id = id), time = 365)$surv]
kmfit[Demographic == "White" | Demographic == "Mixed" | Demographic == "Asian" | Demographic == "Black" | Demographic == "Others" | Demographic == "Unavailable",
      crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~ eth, data = colofit, id = id), time = 365)$surv]
kmfit[Demographic == "IMD 1 (Most deprived)" | Demographic == "IMD 2" | Demographic == "IMD 3" | Demographic == "IMD 4" | Demographic == "IMD 5 (Least deprived)" | Demographic == "IMD Unknown",
      crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~ imd, data = colofit, id = id), time = 365)$surv]
kmfit[Demographic == "East" | Demographic == "East Midlands" | Demographic == "London" | Demographic == "North West" | Demographic == "South East" | Demographic == "South West" | Demographic == "Yorkshire and The Humber",
      crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~ reg, data = colofit, id = id), time = 365)$surv]

## Performance characteristics ----
kmfit[, crc_prev := 1 - crc_free_total]
kmfit[, tp_rate := (1 - `CRC Free FIT>=10`) * test_pos_rate] #true positive rate
kmfit[, fp_rate := (`CRC Free FIT<10`) * test_pos_rate] #false positive rate
kmfit[, test_neg_rate := 1 - test_pos_rate] #test negative rate =those with FIT <10
kmfit[, tn_rate := (crc_free_total) - fp_rate] #true negative rate
kmfit[, fn_rate := (crc_prev) - tp_rate] #false negative rate


## Sensitivity, specificity, positive predictive value (PPV) and negative predictive value (NPV) ----
kmfit[, sens_rate := tp_rate / (tp_rate + fn_rate)]
kmfit[, spec_rate := tn_rate / (fp_rate + tn_rate)]
kmfit[, ppv := 1 - `CRC Free FIT>=10`]
kmfit[, npv := `CRC Free FIT<10`]
kmfit[, nns := 1 / ppv]

# Save results
saveRDS(kmfit, "output/cf8/cf8_fit10_performance_by_demographics.rds")

# Export HTML
print(
  xtable::xtable(kmfit, digits = 4),
  type = "html",
  file = "output/cf8/cf8_fit10_performance_by_demographics.html",
  include.rownames = FALSE
)

# Kaplan Meier table for COLOFIT ----
##COLOFIT risk cut off groups----
colofit[, colo_group := "<0.25%"]
colofit[colofit_surv_predict >= 0.0025, colo_group := ">=0.25%"]
colofit[colofit_surv_predict >= 0.0064, colo_group := ">=0.64%"]
colofit[colofit_surv_predict >= 0.01, colo_group := ">=1%"]
colofit[colofit_surv_predict >= 0.03, colo_group := ">=3%"]
colofit[, colo_group := as.factor(colo_group)]

colofit[, c("cf0.25", "cf0.64", "cf1", "cf3") := FALSE]

colofit[colofit_surv_predict >= 0.0025, cf0.25 := TRUE]
colofit[colofit_surv_predict >= 0.0064, cf0.64 := TRUE]
colofit[colofit_surv_predict >= 0.01, cf1 := TRUE]
colofit[colofit_surv_predict >= 0.03, cf3 := TRUE]

## KM building ----
cf1km <- survfit(Surv(time = fu_days, event = crc_1y) ~ cf1, data = colofit, id = id)
cf1km_year <- survfit(Surv(time = fu_days, event = crc_1y) ~ cf1 + year, data = colofit, id = id)
cf1km_sex <- survfit(Surv(time = fu_days, event = crc_1y) ~ cf1 + sex, data = colofit, id = id)
cf1km_age <- survfit(Surv(time = fu_days, event = crc_1y) ~ cf1 + agecat, data = colofit, id = id)
cf1km_eth <- survfit(Surv(time = fu_days, event = crc_1y) ~ cf1 + eth, data = colofit, id = id)
cf1km_imd <- survfit(Surv(time = fu_days, event = crc_1y) ~ cf1 + imd, data = colofit, id = id)
cf1km_reg <- survfit(Surv(time = fu_days, event = crc_1y) ~ cf1 + reg, data = colofit, id = id)

cf1kmperf <- summary(survfit(Surv(time = fu_days, event = crc_1y) ~  1, data = colofit, id = id), time = 365)$surv

# Kaplein_meier predicted at 365 days 
# overall
sumkm <- summary(cf1km, time = 365)
cf1perf <- cbind(as.data.table(sumkm$strata), sumkm$surv)
setnames(cf1perf, "V1", "cf1")
setnames(cf1perf, "V2", "crc_free")
cf1perf[, cf1 := sub(".*=", "", cf1)]
cf1perf <- dcast(cf1perf, ... ~ cf1, value.var = "crc_free")
setnames(cf1perf, ".", "Demographic")
cf1perf[Demographic == ".", Demographic := "Overall"]
cf1perf_overall <- cf1perf

#year
sumkm_year <- summary(cf1km_year, time = 365)
cf1perf_year <- cbind(as.data.table(sumkm_year$strata), sumkm_year$surv)
cf1perf_year[, cf1 := sub(",.*", "", sub(".*cf1=", "", V1))]
cf1perf_year[, year := sub(".*year=", "", V1)]
cf1perf_year[, V1 := NULL]
setnames(cf1perf_year, "V2", "crc_free")
setcolorder(cf1perf_year, c("cf1", "year", "crc_free"))
cf1perf_year[, year := factor(
  year,
  levels = c("2019", "2020", "2021", "2022", "2023", "2024")
)]
cf1perf_year <- dcast(cf1perf_year, year ~ cf1, value.var = "crc_free")

#sex
sumkm_sex <- summary(cf1km_sex, time = 365)
cf1perf_sex <- cbind(as.data.table(sumkm_sex$strata), sumkm_sex$surv)
cf1perf_sex[, cf1 := sub(",.*", "", sub(".*cf1=", "", V1))]
cf1perf_sex[, sex := sub(" +$", "", sub(".*sex=", "", V1))]
cf1perf_sex[, V1 := NULL]
setnames(cf1perf_sex, "V2", "crc_free")
setcolorder(cf1perf_sex, c("cf1", "sex", "crc_free"))
cf1perf_sex[, sex := factor(
  sex,
  levels = c("female", "male"),
  labels = c("Female", "Male")
)]
cf1perf_sex <- dcast(cf1perf_sex, sex ~ cf1, value.var = "crc_free")

#age
sumkm_age <- summary(cf1km_age, time = 365)
cf1perf_age <- cbind(as.data.table(sumkm_age$strata), sumkm_age$surv)
cf1perf_age[, cf1 := sub(",.*", "", sub(".*cf1=", "", V1))]
cf1perf_age[, age := sub(" +$", "", sub(".*agecat=", "", V1))]
cf1perf_age[, V1 := NULL]
setnames(cf1perf_age, "V2", "crc_free")
setcolorder(cf1perf_age, c("cf1", "age", "crc_free"))
cf1perf_age[, age := factor(
  age,
  levels = c("18-39", "40-49", "50-59", "60-69", "70-79", ">=80")
)]
cf1perf_age <- dcast(cf1perf_age, age ~ cf1, value.var = "crc_free")


#Ethnicity
sumkm_eth <- summary(cf1km_eth, time = 365)
cf1perf_eth <- cbind(as.data.table(sumkm_eth$strata), sumkm_eth$surv)
cf1perf_eth[, cf1 := sub(",.*", "", sub(".*cf1=", "", V1))]
cf1perf_eth[, eth := sub(" +$", "", sub(".*eth=", "", V1))]
cf1perf_eth[, V1 := NULL]
setnames(cf1perf_eth, "V2", "crc_free")
setcolorder(cf1perf_eth, c("cf1", "eth", "crc_free"))
cf1perf_eth[, eth := factor(
  eth,
  levels = c("White", "Mixed", "Asian", "Black", "Others", "Unavailable")
)]
cf1perf_eth <- dcast(cf1perf_eth, eth ~ cf1, value.var = "crc_free")


#IMD
sumkm_imd <- summary(cf1km_imd, time = 365)
cf1perf_imd <- cbind(as.data.table(sumkm_imd$strata), sumkm_imd$surv)
cf1perf_imd[, cf1 := sub(",.*", "", sub(".*cf1=", "", V1))]
cf1perf_imd[, imd := sub(" +$", "", sub(".*imd=", "", V1))]
cf1perf_imd[, V1 := NULL]
setnames(cf1perf_imd, "V2", "crc_free")
setcolorder(cf1perf_imd, c("cf1", "imd", "crc_free"))
cf1perf_imd[, imd := factor(
  imd,
  levels = c(
    "1 (most deprived)",
    "2",
    "3",
    "4",
    "5 (least deprived)",
    "unknown"
  ),
  labels = c(
    "IMD 1 (Most deprived)",
    "IMD 2",
    "IMD 3",
    "IMD 4",
    "IMD 5 (Least deprived)",
    "IMD Unknown"
  )
)]
cf1perf_imd <- dcast(cf1perf_imd, imd ~ cf1, value.var = "crc_free")

#Region
sumkm_reg <- summary(cf1km_reg, time = 365)
cf1perf_reg <- cbind(as.data.table(sumkm_reg$strata), sumkm_reg$surv)
cf1perf_reg[, cf1 := sub(",.*", "", sub(".*cf1=", "", V1))]
cf1perf_reg[, reg := sub(" +$", "", sub(".*reg=", "", V1))]
cf1perf_reg[, V1 := NULL]
setnames(cf1perf_reg, "V2", "crc_free")
setcolorder(cf1perf_reg, c("cf1", "reg", "crc_free"))
cf1perf_reg[, reg := factor(
  reg,
  levels = c(
    "East",
    "East Midlands",
    "London",
    "North West",
    "South East",
    "South West",
    "Yorkshire and The Humber"
  )
)]
cf1perf_reg <- dcast(cf1perf_reg, reg ~ cf1, value.var = "crc_free")


kmcf1 <- rbind(cf1perf_overall, cf1perf_year, cf1perf_sex, cf1perf_age, cf1perf_eth, cf1perf_imd, cf1perf_reg,
               use.names = F)
setnames(kmcf1, c("FALSE", "TRUE"), c("CRC Free CF<1", "CRC Free CF>=1"))

## Put into table ----
kmcf1[Demographic == "Overall",test_pos_rate := colofit[cf1 == TRUE, .N]/colofit[, .N]]

# Year
kmcf1[Demographic == "2019",test_pos_rate := colofit[cf1 == 1 & year == "2019", .N]/colofit[year == "2019", .N]]
kmcf1[Demographic == "2020",test_pos_rate := colofit[cf1 == 1 & year == "2020", .N]/colofit[year == "2020", .N]]
kmcf1[Demographic == "2021",test_pos_rate := colofit[cf1 == 1 & year == "2021", .N]/colofit[year == "2021", .N]]
kmcf1[Demographic == "2022",test_pos_rate := colofit[cf1 == 1 & year == "2022", .N]/colofit[year == "2022", .N]]
kmcf1[Demographic == "2023",test_pos_rate := colofit[cf1 == 1 & year == "2023", .N]/colofit[year == "2023", .N]]
kmcf1[Demographic == "2024",test_pos_rate := colofit[cf1 == 1 & year == "2024", .N]/colofit[year == "2024", .N]]

# Sex
kmcf1[Demographic == "Female",test_pos_rate := colofit[cf1 == 1 & sex == "female", .N]/colofit[sex == "female", .N]]
kmcf1[Demographic == "Male",test_pos_rate := colofit[cf1 == 1 & sex == "male", .N]/colofit[sex == "male", .N]]

# Age
kmcf1[Demographic == "18-39",test_pos_rate := colofit[cf1 == 1 & agecat == "18-39", .N]/colofit[agecat == "18-39", .N]]
kmcf1[Demographic == "40-49",test_pos_rate := colofit[cf1 == 1 & agecat == "40-49", .N]/colofit[agecat == "40-49", .N]]
kmcf1[Demographic == "50-59",test_pos_rate := colofit[cf1 == 1 & agecat == "50-59", .N]/colofit[agecat == "50-59", .N]]
kmcf1[Demographic == "60-69",test_pos_rate := colofit[cf1 == 1 & agecat == "60-69", .N]/colofit[agecat == "60-69", .N]]
kmcf1[Demographic == "70-79",test_pos_rate := colofit[cf1 == 1 & agecat == "70-79", .N]/colofit[agecat == "70-79", .N]]
kmcf1[Demographic == ">=80",test_pos_rate := colofit[cf1 == 1 & agecat == ">=80", .N]/colofit[agecat == ">=80", .N]]

# Ethnicity
kmcf1[Demographic == "White", test_pos_rate := colofit[cf1 == 1 & eth == "White", .N]/colofit[eth == "White", .N]]
kmcf1[Demographic == "Mixed", test_pos_rate := colofit[cf1 == 1 & eth == "Mixed", .N]/colofit[eth == "Mixed", .N]]
kmcf1[Demographic == "Asian", test_pos_rate := colofit[cf1 == 1 & eth == "Asian", .N]/colofit[eth == "Asian", .N]]
kmcf1[Demographic == "Black", test_pos_rate := colofit[cf1 == 1 & eth == "Black", .N]/colofit[eth == "Black", .N]]
kmcf1[Demographic == "Others", test_pos_rate := colofit[cf1 == 1 & eth == "Others", .N]/colofit[eth == "Others", .N]]
kmcf1[Demographic == "Unavailable", test_pos_rate := colofit[cf1 == 1 & eth == "Unavailable", .N]/colofit[eth == "Unavailable", .N]]

# IMD
kmcf1[Demographic == "IMD 1 (Most deprived)", test_pos_rate := colofit[cf1 == TRUE & imd == "1 (most deprived)", .N]/colofit[imd == "1 (most deprived)", .N]]
kmcf1[Demographic == "IMD 2", test_pos_rate := colofit[cf1 == TRUE & imd == "2", .N]/colofit[imd == "2", .N]]
kmcf1[Demographic == "IMD 3", test_pos_rate := colofit[cf1 == TRUE & imd == "3", .N]/colofit[imd == "3", .N]]
kmcf1[Demographic == "IMD 4", test_pos_rate := colofit[cf1 == TRUE & imd == "4", .N]/colofit[imd == "4", .N]]
kmcf1[Demographic == "IMD 5 (Least deprived)", test_pos_rate := colofit[cf1 == TRUE & imd == "5 (least deprived)", .N]/colofit[imd == "5 (least deprived)", .N]]
kmcf1[Demographic == "IMD Unknown", test_pos_rate := colofit[cf1 == TRUE & imd == "unknown", .N]/colofit[imd == "unknown", .N]]

# Region
kmcf1[Demographic == "East", test_pos_rate := colofit[cf1 == 1 & reg == "East", .N]/colofit[reg == "East", .N]]
kmcf1[Demographic == "East Midlands", test_pos_rate := colofit[cf1 == 1 & reg == "East Midlands", .N]/colofit[reg == "East Midlands", .N]]
kmcf1[Demographic == "London", test_pos_rate := colofit[cf1 == 1 & reg == "London", .N]/colofit[reg == "London", .N]]
kmcf1[Demographic == "North West", test_pos_rate := colofit[cf1 == 1 & reg == "North West", .N]/colofit[reg == "North West", .N]]
kmcf1[Demographic == "South East", test_pos_rate := colofit[cf1 == 1 & reg == "South East", .N]/colofit[reg == "South East", .N]]
kmcf1[Demographic == "South West", test_pos_rate := colofit[cf1 == 1 & reg == "South West", .N]/colofit[reg == "South West", .N]]
kmcf1[Demographic == "Yorkshire and The Humber", test_pos_rate := colofit[cf1 == 1 & reg == "Yorkshire and The Humber", .N]/colofit[reg == "Yorkshire and The Humber", .N]]


## Add overall crc free ----
kmcf1[Demographic == "Overall", 
      crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~  1, data = colofit, id = id), time = 365)$surv]
kmcf1[Demographic == "2019" |Demographic == "2020" | Demographic == "2021" | Demographic == "2022" | Demographic == "2023" |Demographic == "2024",
      crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~  year, data = colofit, id = id), time = 365)$surv]
kmcf1[Demographic == "Female" | Demographic == "Male",  
      crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~  sex, data = colofit, id = id), time = 365)$surv]
kmcf1[Demographic == "18-39" |Demographic == "40-49" | Demographic == "50-59" | Demographic == "60-69" | Demographic == "70-79" | Demographic == ">=80",
      crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~  agecat, data = colofit, id = id), time = 365)$surv]
kmcf1[Demographic == "White" | Demographic == "Mixed" | Demographic == "Asian" | Demographic == "Black" | Demographic == "Others" | Demographic == "Unavailable",
      crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~ eth, data = colofit, id = id), time = 365)$surv]
kmcf1[Demographic == "IMD 1 (Most deprived)" | Demographic == "IMD 2" | Demographic == "IMD 3" | Demographic == "IMD 4" | Demographic == "IMD 5 (Least deprived)" | Demographic == "IMD Unknown",
      crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~ imd, data = colofit, id = id), time = 365)$surv]
kmcf1[Demographic == "East" | Demographic == "East Midlands" | Demographic == "London" | Demographic == "North West" | Demographic == "South East" | Demographic == "South West" | Demographic == "Yorkshire and The Humber",
      crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~ reg, data = colofit, id = id), time = 365)$surv]

## Performance characteristics ----
kmcf1[, crc_prev := 1 - crc_free_total]
kmcf1[, tp_rate := (1 - `CRC Free CF>=1`) * test_pos_rate] #true positive rate
kmcf1[, fp_rate := (`CRC Free CF<1`) * test_pos_rate] #false positive rate
kmcf1[, test_neg_rate := 1 - test_pos_rate] #test negative rate =those with FIT <10
kmcf1[, tn_rate := (crc_free_total) - fp_rate] #true negative rate
kmcf1[, fn_rate := (crc_prev) - tp_rate] #false negative rate


## Sensitivity, specificity, positive predictive value (PPV) and negative predictive value (NPV) ----
kmcf1[, sens_rate := tp_rate / (tp_rate + fn_rate)]
kmcf1[, spec_rate := tn_rate / (fp_rate + tn_rate)]
kmcf1[, ppv := 1 - `CRC Free CF>=1`]
kmcf1[, npv := `CRC Free CF<1`]
kmcf1[, nns := 1 / ppv]

# Save results
saveRDS(kmcf1, "output/cf8/cf8_cf1_performance_by_demographics.rds")

# Export HTML
print(
  xtable::xtable(kmcf1, digits = 4),
  type = "html",
  file = "output/cf8/cf8_cf1_performance_by_demographics.html",
  include.rownames = FALSE
)
