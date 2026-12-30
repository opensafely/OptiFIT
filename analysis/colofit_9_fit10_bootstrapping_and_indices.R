#COLOFIT OpenSafely External validation script for Net Benefit and impact on urgent cancer referrals -----
library(rms)
library(data.table)
library(survival)
library(xtable)
library(graphics)
library(here)
options(scipen = 1000000)
dir.create("output/cf9", recursive = TRUE, showWarnings = FALSE)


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

# Check one sample's survival estimates ----
# # Set seed for reproducibility
# set.seed(123)
# 
# # 1. Generate ONE bootstrap sample
# samp <- colofit[sample(
#   1:nrow(colofit),
#   size = nrow(colofit),
#   replace = TRUE
# )]
# 
# # 2. Create unique bootstrap ID
# samp[, boot_id := .I]
# 
# # 3. Check sample size and duplicates
# cat("Total rows:", nrow(samp), "\n")
# cat("Unique original IDs:", uniqueN(samp$id), "\n")
# cat("Unique bootstrap IDs:", uniqueN(samp$boot_id), "\n")
# cat("Duplicated original IDs:", sum(duplicated(samp$id)), "\n")
# 
# # 4. Run survfit using original ID
# fit_original_id <- survfit(
#   Surv(fu_days, crc_1y) ~ fit10,
#   data = samp,
#   id = id
# )
# 
# # 5. Run survfit using bootstrap ID
# fit_boot_id <- survfit(
#   Surv(fu_days, crc_1y) ~ fit10,
#   data = samp,
#   id = boot_id
# )
# 
# # 6. Compare number of observations and subjects
# cat("\nOriginal ID:\n")
# print(fit_original_id$n)
# print(fit_original_id$n.id)
# 
# cat("\nBootstrap ID:\n")
# print(fit_boot_id$n)
# print(fit_boot_id$n.id)
# 
# # 7. Compare 365-day survival estimates
# cat("\nSurvival estimates using original ID:\n")
# print(summary(fit_original_id, times = 365)$surv)
# 
# cat("\nSurvival estimates using bootstrap ID:\n")
# print(summary(fit_boot_id, times = 365)$surv)
# 
# # Compare standard errors
# summary(fit_original_id, times = 365)$std.err
# summary(fit_boot_id, times = 365)$std.err
# 
# # Compare numbers at risk
# summary(fit_original_id, times = 365)$n.risk
# summary(fit_boot_id, times = 365)$n.risk
# 
# # Compare number of events
# summary(fit_original_id, times = 365)$n.event
# summary(fit_boot_id, times = 365)$n.event


# Generate bootstrap indices ----
set.seed(123)
bootstrap_indices <- vector("list", 1000)
for (x in 1:1000) {
  bootstrap_indices[[x]] <- sample(
    1:nrow(colofit),
    size = nrow(colofit),
    replace = TRUE
  )
}
saveRDS(
  bootstrap_indices,
  "output/cf9/cf9_bootstrap_indices.rds"
)

# Bootstrapping: FIT 10 ----

for(x in 1:5){
  # Bootstrap sample
  samp <- colofit[bootstrap_indices[[x]]]

  # Check duplicated original IDs
  print(paste("Bootstrap iteration:", x))
  print(paste("Duplicated original IDs:", sum(duplicated(samp$id))))

  # Create unique bootstrap ID
  samp[, boot_id := .I]

  # Kaplan Meier table for FIT 10 -----
  ## KM building ----
  fit10km <- survfit(Surv(time = fu_days, event = crc_1y) ~ fit10, data = samp, id = boot_id)
  fit10km_year <- survfit(Surv(time = fu_days, event = crc_1y) ~ fit10 + year, data = samp, id = boot_id)
  fit10km_sex <- survfit(Surv(time = fu_days, event = crc_1y) ~ fit10 + sex, data = samp, id = boot_id)
  fit10km_age <- survfit(Surv(time = fu_days, event = crc_1y) ~ fit10 + agecat, data = samp, id = boot_id)
  fit10km_eth <- survfit(Surv(time = fu_days, event = crc_1y) ~ fit10 + eth, data = samp, id = boot_id)
  fit10km_imd <- survfit(Surv(time = fu_days, event = crc_1y) ~ fit10 + imd, data = samp, id = boot_id)
  fit10km_reg <- survfit(Surv(time = fu_days, event = crc_1y) ~ fit10 + reg, data = samp, id = boot_id)
  kmperf <- summary(survfit(Surv(time = fu_days, event = crc_1y) ~  1, data = samp, id = boot_id), time = 365)$surv

  # Kaplein_meier predicted at 365 days ----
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

  ## Put into table ----
  kmfit[Demographic == "Overall",test_pos_rate := samp[fit10 == TRUE, .N]/samp[, .N]]

  # Year
  kmfit[Demographic == "2019",test_pos_rate := samp[fit10 == TRUE & year == "2019", .N]/samp[year == "2019", .N]]
  kmfit[Demographic == "2020",test_pos_rate := samp[fit10 == TRUE & year == "2020", .N]/samp[year == "2020", .N]]
  kmfit[Demographic == "2021",test_pos_rate := samp[fit10 == TRUE & year == "2021", .N]/samp[year == "2021", .N]]
  kmfit[Demographic == "2022",test_pos_rate := samp[fit10 == TRUE & year == "2022", .N]/samp[year == "2022", .N]]
  kmfit[Demographic == "2023",test_pos_rate := samp[fit10 == TRUE & year == "2023", .N]/samp[year == "2023", .N]]
  kmfit[Demographic == "2024",test_pos_rate := samp[fit10 == TRUE & year == "2024", .N]/samp[year == "2024", .N]]

  # Sex
  kmfit[Demographic == "Female",test_pos_rate := samp[fit10 == TRUE & sex == "female", .N]/samp[sex == "female", .N]]
  kmfit[Demographic == "Male",test_pos_rate := samp[fit10 == TRUE & sex == "male", .N]/samp[sex == "male", .N]]

  # Age
  kmfit[Demographic == "18-39",test_pos_rate := samp[fit10 == TRUE & agecat == "18-39", .N]/samp[agecat == "18-39", .N]]
  kmfit[Demographic == "40-49",test_pos_rate := samp[fit10 == TRUE & agecat == "40-49", .N]/samp[agecat == "40-49", .N]]
  kmfit[Demographic == "50-59",test_pos_rate := samp[fit10 == TRUE & agecat == "50-59", .N]/samp[agecat == "50-59", .N]]
  kmfit[Demographic == "60-69",test_pos_rate := samp[fit10 == TRUE & agecat == "60-69", .N]/samp[agecat == "60-69", .N]]
  kmfit[Demographic == "70-79",test_pos_rate := samp[fit10 == TRUE & agecat == "70-79", .N]/samp[agecat == "70-79", .N]]
  kmfit[Demographic == ">=80",test_pos_rate := samp[fit10 == TRUE & agecat == ">=80", .N]/samp[agecat == ">=80", .N]]

  # Ethnicity
  kmfit[Demographic == "White", test_pos_rate := samp[fit10 == TRUE & eth == "White", .N]/samp[eth == "White", .N]]
  kmfit[Demographic == "Mixed", test_pos_rate := samp[fit10 == TRUE & eth == "Mixed", .N]/samp[eth == "Mixed", .N]]
  kmfit[Demographic == "Asian", test_pos_rate := samp[fit10 == TRUE & eth == "Asian", .N]/samp[eth == "Asian", .N]]
  kmfit[Demographic == "Black", test_pos_rate := samp[fit10 == TRUE & eth == "Black", .N]/samp[eth == "Black", .N]]
  kmfit[Demographic == "Others", test_pos_rate := samp[fit10 == TRUE & eth == "Others", .N]/samp[eth == "Others", .N]]
  kmfit[Demographic == "Unavailable", test_pos_rate := samp[fit10 == TRUE & eth == "Unavailable", .N]/samp[eth == "Unavailable", .N]]

  # IMD
  kmfit[Demographic == "IMD 1 (Most deprived)", test_pos_rate := samp[fit10 == TRUE & imd == "1 (most deprived)", .N]/samp[imd == "1 (most deprived)", .N]]
  kmfit[Demographic == "IMD 2", test_pos_rate := samp[fit10 == TRUE & imd == "2", .N]/samp[imd == "2", .N]]
  kmfit[Demographic == "IMD 3", test_pos_rate := samp[fit10 == TRUE & imd == "3", .N]/samp[imd == "3", .N]]
  kmfit[Demographic == "IMD 4", test_pos_rate := samp[fit10 == TRUE & imd == "4", .N]/samp[imd == "4", .N]]
  kmfit[Demographic == "IMD 5 (Least deprived)", test_pos_rate := samp[fit10 == TRUE & imd == "5 (least deprived)", .N]/samp[imd == "5 (least deprived)", .N]]
  kmfit[Demographic == "IMD Unknown", test_pos_rate := samp[fit10 == TRUE & imd == "unknown", .N]/samp[imd == "unknown", .N]]

  # Region
  kmfit[Demographic == "East", test_pos_rate := samp[fit10 == TRUE & reg == "East", .N]/samp[reg == "East", .N]]
  kmfit[Demographic == "East Midlands", test_pos_rate := samp[fit10 == TRUE & reg == "East Midlands", .N]/samp[reg == "East Midlands", .N]]
  kmfit[Demographic == "London", test_pos_rate := samp[fit10 == TRUE & reg == "London", .N]/samp[reg == "London", .N]]
  kmfit[Demographic == "North West", test_pos_rate := samp[fit10 == TRUE & reg == "North West", .N]/samp[reg == "North West", .N]]
  kmfit[Demographic == "South East", test_pos_rate := samp[fit10 == TRUE & reg == "South East", .N]/samp[reg == "South East", .N]]
  kmfit[Demographic == "South West", test_pos_rate := samp[fit10 == TRUE & reg == "South West", .N]/samp[reg == "South West", .N]]
  kmfit[Demographic == "Yorkshire and The Humber", test_pos_rate := samp[fit10 == TRUE & reg == "Yorkshire and The Humber", .N]/samp[reg == "Yorkshire and The Humber", .N]]

  ## Add overall crc free ----
  kmfit[Demographic == "Overall",
        crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~  1, data = samp, id = boot_id), time = 365)$surv]
  kmfit[Demographic == "2019" |Demographic == "2020" | Demographic == "2021" | Demographic == "2022" | Demographic == "2023" |Demographic == "2024",
        crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~  year, data = samp, id = boot_id), time = 365)$surv]
  kmfit[Demographic == "Female" | Demographic == "Male",
        crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~  sex, data = samp, id = boot_id), time = 365)$surv]
  kmfit[Demographic == "18-39" |Demographic == "40-49" | Demographic == "50-59" | Demographic == "60-69" | Demographic == "70-79" | Demographic == ">=80",
        crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~  agecat, data = samp, id = boot_id), time = 365)$surv]
  kmfit[Demographic == "White" | Demographic == "Mixed" | Demographic == "Asian" | Demographic == "Black" | Demographic == "Others" | Demographic == "Unavailable",
        crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~ eth, data = samp, id = boot_id), time = 365)$surv]
  kmfit[Demographic == "IMD 1 (Most deprived)" | Demographic == "IMD 2" | Demographic == "IMD 3" | Demographic == "IMD 4" | Demographic == "IMD 5 (Least deprived)" | Demographic == "IMD Unknown",
        crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~ imd, data = samp, id = boot_id), time = 365)$surv]
  kmfit[Demographic == "East" | Demographic == "East Midlands" | Demographic == "London" | Demographic == "North West" | Demographic == "South East" | Demographic == "South West" | Demographic == "Yorkshire and The Humber",
        crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~ reg, data = samp, id = boot_id), time = 365)$surv]

  # Performance characteristics ----
  kmfit[, crc_prev := 1 - crc_free_total]
  kmfit[, tp_rate := (1 - `CRC Free FIT>=10`) * test_pos_rate] #true positive rate
  kmfit[, fp_rate := (`CRC Free FIT<10`) * test_pos_rate] #false positive rate
  kmfit[, test_neg_rate := 1 - test_pos_rate] #test negative rate =those with FIT <10
  kmfit[, tn_rate := (crc_free_total) - fp_rate] #true negative rate
  kmfit[, fn_rate := (crc_prev) - tp_rate] #false negative rate

  # Sensitivity, specificity, positive predictive value (PPV) and negative predictive value (NPV) ----
  kmfit[, sens_rate := tp_rate / (tp_rate + fn_rate)]
  kmfit[, spec_rate := tn_rate / (fp_rate + tn_rate)]
  kmfit[, ppv := 1 - `CRC Free FIT>=10`]
  kmfit[, npv := `CRC Free FIT<10`]
  kmfit[, nns := 1 / ppv]

  # Check overall results for this bootstrap iteration
  print(kmfit[Demographic == "Overall"])

  # Save results
  kmfit <- melt(kmfit, id.vars = c("Demographic"))
  setnames(kmfit, "value", paste0("value", x))

  #now save all the tables for this iteration of the bootstrap loop
  tabfit10 <- as.data.table(t(kmfit))
  remove(kmfit)

  if (x == 1) {
    fwrite(tabfit10,
           file = "output/cf9/cf9_tabfit10_overall.csv")
  } else {
    tabfit10 <- tabfit10[3, ]
    fwrite(tabfit10,
           file = "output/cf9/cf9_tabfit10_overall.csv",
           append = TRUE,
           col.names = FALSE)
  }
  print(x)
}

boot_results <- fread("output/cf9/cf9_tabfit10_overall.csv")

saveRDS(boot_results,
        "output/cf9/cf9_tabfit10_overall.rds")

# Export HTML
print(
  xtable::xtable(boot_results, digits = 4),
  type = "html",
  file = "output/cf9/cf9_tabfit10_overall.html",
  include.rownames = FALSE
)
