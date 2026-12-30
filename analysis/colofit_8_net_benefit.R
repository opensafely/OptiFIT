#COLOFIT Welsh External validation script for Net Benefit and impact on urgent cancer referrals-----
library(rms)
library(CalibrationCurves)
library(data.table)
library(survival)
library(xtable)
library(graphics)
library(dcurves)
library(here)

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


#Net Benefit and impact on urgent cancer referrals 
#Kaplan Meier table for FIT 10 -----
# KM building
fit10km <- survfit(Surv(time = fu_days, event = crc_1y) ~ fit10, data = colofit, id = id)
fit10km_year <- survfit(Surv(time = fu_days, event = crc_1y) ~ fit10 + year, data = colofit, id = id)
fit10km_sex <- survfit(Surv(time = fu_days, event = crc_1y) ~ fit10 + sex, data = colofit, id = id)
fit10km_age <- survfit(Surv(time = fu_days, event = crc_1y) ~ fit10 + agecat, data = colofit, id = id)
fit10km_eth <- survfit(Surv(time = fu_days, event = crc_1y) ~ fit10 + eth, data = colofit, id = id)
fit10km_imd <- survfit(Surv(time = fu_days, event = crc_1y) ~ fit10 + imd, data = colofit, id = id)
fit10km_reg <- survfit(Surv(time = fu_days, event = crc_1y) ~ fit10 + reg, data = colofit, id = id)


kmperf <- summary(survfit(Surv(time = fu_days, event = crc_1y) ~  1, data = colofit, id = id), time = 365)$surv

#Kaplein_meier predicted at 365 days 
#overall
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
  levels = c("male", "female"),
  labels = c("Male", "Female")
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
  levels = c("18-40", "40-49", "50-59", "60-69", "70-79", ">=80")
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


#KM table for fit10
kmfit[Demographic == "Overall",test_pos_rate := colofit[fit10 == TRUE, .N]/colofit[, .N]]

# Year
kmfit[Demographic == "2019",test_pos_rate := colofit[fit10 == 1 & year == "2019", .N]/colofit[year == "2019", .N]]
kmfit[Demographic == "2020",test_pos_rate := colofit[fit10 == 1 & year == "2020", .N]/colofit[year == "2020", .N]]
kmfit[Demographic == "2021",test_pos_rate := colofit[fit10 == 1 & year == "2021", .N]/colofit[year == "2021", .N]]
kmfit[Demographic == "2022",test_pos_rate := colofit[fit10 == 1 & year == "2022", .N]/colofit[year == "2022", .N]]
kmfit[Demographic == "2023",test_pos_rate := colofit[fit10 == 1 & year == "2023", .N]/colofit[year == "2023", .N]]
kmfit[Demographic == "2024",test_pos_rate := colofit[fit10 == 1 & year == "2024", .N]/colofit[year == "2024", .N]]

# Sex
kmfit[Demographic == "Male",test_pos_rate := colofit[fit10 == 1 & sex == "male", .N]/colofit[sex == "male", .N]]
kmfit[Demographic == "Female",test_pos_rate := colofit[fit10 == 1 & sex == "female", .N]/colofit[sex == "female", .N]]
########################################
# Age
kmfit[Demographic == "18-39",test_pos_rate := colofit[fit10 == 1 & agecat == "18-39", .N]/colofit[agecat == "18-39", .N]]
kmfit[Demographic == "40-49",test_pos_rate := colofit[fit10 == 1 & agecat == "<50", .N]/colofit[agecat == "<50", .N]]
kmfit[Demographic == "50-59",test_pos_rate := colofit[fit10 == 1 & agecat == "50-59", .N]/colofit[agecat == "50-59", .N]]
kmfit[Demographic == "60-69",test_pos_rate := colofit[fit10 == 1 & agecat == "60-69", .N]/colofit[agecat == "60-69", .N]]
kmfit[Demographic == "70-79",test_pos_rate := colofit[fit10 == 1 & agecat == "70-79", .N]/colofit[agecat == "70-79", .N]]
kmfit[Demographic == ">=80",test_pos_rate := colofit[fit10 == 1 & agecat == ">=80", .N]/colofit[agecat == ">=80", .N]]
#and IMD
kmfit[Demographic == "IMD 1 (most deprived) ",test_pos_rate := colofit[fit10 == 1 & imd_cat == "IMD 1 (most deprived)", .N]/colofit[imd_cat == "IMD 1 (most deprived)", .N]]
kmfit[Demographic == "IMD 2",test_pos_rate := colofit[fit10 == 1 & imd_cat == "IMD 2", .N]/colofit[imd_cat == "IMD 2", .N]]
kmfit[Demographic == "IMD 3",test_pos_rate := colofit[fit10 == 1 & imd_cat == "IMD 3", .N]/colofit[imd_cat == "IMD 3", .N]]
kmfit[Demographic == "IMD 4",test_pos_rate := colofit[fit10 == 1 & imd_cat == "IMD 4", .N]/colofit[imd_cat == "IMD 4", .N]]
kmfit[Demographic == "IMD 5 (least deprived)",test_pos_rate := colofit[fit10 == 1 & imd_cat == "IMD 5 (least deprived)", .N]/colofit[imd_cat == "IMD 5 (least deprived)", .N]]

#then the rest



kmfit[Demographic == "Overall", 
      crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~  1, data = colofit, id = id), time = 365)$surv]
kmfit[Demographic == "Male" | Demographic == "Female",  
      crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~  sex, data = colofit, id = id), time = 365)$surv]
kmfit[Demographic == "<50" | Demographic == "50-59" | Demographic == "60-69" | Demographic == "70-79" | Demographic == "80+",
      crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~  agecat, data = colofit, id = id), time = 365)$surv]
kmfit[Demographic == "IMD 1 (most deprived) " | Demographic == "IMD 2" | Demographic == "IMD 3" | Demographic == "IMD 4" | Demographic == "IMD 5 (least deprived)",
      crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~  imd_cat, data = colofit, id = id), time = 365)$surv]
kmfit[Demographic == "2020" | Demographic == "2021" | Demographic == "2022" | Demographic == "2023" |Demographic == "2024",
      crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~  year, data = colofit, id = id), time = 365)$surv]

kmfit[, crc_prev := 1 - crc_free_total]
kmfit[, tp_rate := (1 - `CRC Free FIT>=10`) * test_pos_rate] #true positive rate
kmfit[, fp_rate := (`CRC Free FIT<10`) * test_pos_rate] #false positive rate
kmfit[, test_neg_rate := 1 - test_pos_rate] #test negative rate =those with FIT <10
kmfit[, tn_rate := (crc_free_total) - fp_rate] #true negative rate
kmfit[, fn_rate := (crc_prev) - tp_rate] #false negative rate


#Sensitivity, specificity, positive predictive value (PPV) and negative predictive value (NPV)
kmfit[, sens_rate := tp_rate / (tp_rate + fn_rate)][,
                                                    spec_rate :=  tn_rate / (fp_rate + tn_rate)][,
                                                                                                 ppv := 1 - `CRC Free FIT>=10`][,
                                                                                                                                #Number needed to scope (NNS); number of patients required to under colonoscopy to detect one CRC at FIT cut off 10.                                                                                                                                npv := `CRC Free FIT<10`]
                                                                                                                                kmfit[, nns := 1/ ppv] 
                                                                                                                                
                                                                                                                                
                                                                                                                                print(xtable(kmfit, digits = 7),
                                                                                                                                      type = "html",
                                                                                                                                      file = "tables/fit10_Performance_by_demographics.html")
                                                                                                                                
