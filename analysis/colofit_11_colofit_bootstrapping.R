#COLOFIT OpenSafely External validation script for Net Benefit and impact on urgent cancer referrals -----
library(rms)
library(data.table)
library(survival)
library(xtable)
library(graphics)
library(here)
options(scipen = 1000000)
dir.create("output/cf11", recursive = TRUE, showWarnings = FALSE)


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
bootstrap_indices <- readRDS("output/cf9/cf9_bootstrap_indices.rds")

var.names <- c("year", "sex",  "agecat", "eth", "imd", "reg")

# Bootstrapping: Colofit 1% ----

for(x in 1:1000){
  # Bootstrap sample
  samp <- colofit[bootstrap_indices[[x]]]
  
  # Check duplicated original IDs
  print(paste("Bootstrap iteration:", x))
  print(paste("Duplicated original IDs:", sum(duplicated(samp$id))))
  
  # Create unique bootstrap ID
  samp[, boot_id := .I]
  
  ## KM building ----
  cf1km <- survfit(Surv(time = fu_days, event = crc_1y) ~ cf1, data = samp, id = boot_id)
  cf1km_year <- survfit(Surv(time = fu_days, event = crc_1y) ~ cf1 + year, data = samp, id = boot_id)
  cf1km_sex <- survfit(Surv(time = fu_days, event = crc_1y) ~ cf1 + sex, data = samp, id = boot_id)
  cf1km_age <- survfit(Surv(time = fu_days, event = crc_1y) ~ cf1 + agecat, data = samp, id = boot_id)
  cf1km_eth <- survfit(Surv(time = fu_days, event = crc_1y) ~ cf1 + eth, data = samp, id = boot_id)
  cf1km_imd <- survfit(Surv(time = fu_days, event = crc_1y) ~ cf1 + imd, data = samp, id = boot_id)
  cf1km_reg <- survfit(Surv(time = fu_days, event = crc_1y) ~ cf1 + reg, data = samp, id = boot_id)
  
  cf1kmperf <- summary(survfit(Surv(time = fu_days, event = crc_1y) ~  1, data = samp, id = boot_id), time = 365)$surv
  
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
  kmcf1[Demographic == "Overall",test_pos_rate := samp[cf1 == TRUE, .N]/samp[, .N]]
  
  # Year
  kmcf1[Demographic == "2019",test_pos_rate := samp[cf1 == 1 & year == "2019", .N]/samp[year == "2019", .N]]
  kmcf1[Demographic == "2020",test_pos_rate := samp[cf1 == 1 & year == "2020", .N]/samp[year == "2020", .N]]
  kmcf1[Demographic == "2021",test_pos_rate := samp[cf1 == 1 & year == "2021", .N]/samp[year == "2021", .N]]
  kmcf1[Demographic == "2022",test_pos_rate := samp[cf1 == 1 & year == "2022", .N]/samp[year == "2022", .N]]
  kmcf1[Demographic == "2023",test_pos_rate := samp[cf1 == 1 & year == "2023", .N]/samp[year == "2023", .N]]
  kmcf1[Demographic == "2024",test_pos_rate := samp[cf1 == 1 & year == "2024", .N]/samp[year == "2024", .N]]
  
  # Sex
  kmcf1[Demographic == "Female",test_pos_rate := samp[cf1 == 1 & sex == "female", .N]/samp[sex == "female", .N]]
  kmcf1[Demographic == "Male",test_pos_rate := samp[cf1 == 1 & sex == "male", .N]/samp[sex == "male", .N]]
  
  # Age
  kmcf1[Demographic == "18-39",test_pos_rate := samp[cf1 == 1 & agecat == "18-39", .N]/samp[agecat == "18-39", .N]]
  kmcf1[Demographic == "40-49",test_pos_rate := samp[cf1 == 1 & agecat == "40-49", .N]/samp[agecat == "40-49", .N]]
  kmcf1[Demographic == "50-59",test_pos_rate := samp[cf1 == 1 & agecat == "50-59", .N]/samp[agecat == "50-59", .N]]
  kmcf1[Demographic == "60-69",test_pos_rate := samp[cf1 == 1 & agecat == "60-69", .N]/samp[agecat == "60-69", .N]]
  kmcf1[Demographic == "70-79",test_pos_rate := samp[cf1 == 1 & agecat == "70-79", .N]/samp[agecat == "70-79", .N]]
  kmcf1[Demographic == ">=80",test_pos_rate := samp[cf1 == 1 & agecat == ">=80", .N]/samp[agecat == ">=80", .N]]
  
  # Ethnicity
  kmcf1[Demographic == "White", test_pos_rate := samp[cf1 == 1 & eth == "White", .N]/samp[eth == "White", .N]]
  kmcf1[Demographic == "Mixed", test_pos_rate := samp[cf1 == 1 & eth == "Mixed", .N]/samp[eth == "Mixed", .N]]
  kmcf1[Demographic == "Asian", test_pos_rate := samp[cf1 == 1 & eth == "Asian", .N]/samp[eth == "Asian", .N]]
  kmcf1[Demographic == "Black", test_pos_rate := samp[cf1 == 1 & eth == "Black", .N]/samp[eth == "Black", .N]]
  kmcf1[Demographic == "Others", test_pos_rate := samp[cf1 == 1 & eth == "Others", .N]/samp[eth == "Others", .N]]
  kmcf1[Demographic == "Unavailable", test_pos_rate := samp[cf1 == 1 & eth == "Unavailable", .N]/samp[eth == "Unavailable", .N]]
  
  # IMD
  kmcf1[Demographic == "IMD 1 (Most deprived)", test_pos_rate := samp[cf1 == TRUE & imd == "1 (most deprived)", .N]/samp[imd == "1 (most deprived)", .N]]
  kmcf1[Demographic == "IMD 2", test_pos_rate := samp[cf1 == TRUE & imd == "2", .N]/samp[imd == "2", .N]]
  kmcf1[Demographic == "IMD 3", test_pos_rate := samp[cf1 == TRUE & imd == "3", .N]/samp[imd == "3", .N]]
  kmcf1[Demographic == "IMD 4", test_pos_rate := samp[cf1 == TRUE & imd == "4", .N]/samp[imd == "4", .N]]
  kmcf1[Demographic == "IMD 5 (Least deprived)", test_pos_rate := samp[cf1 == TRUE & imd == "5 (least deprived)", .N]/samp[imd == "5 (least deprived)", .N]]
  kmcf1[Demographic == "IMD Unknown", test_pos_rate := samp[cf1 == TRUE & imd == "unknown", .N]/samp[imd == "unknown", .N]]
  
  # Region
  kmcf1[Demographic == "East", test_pos_rate := samp[cf1 == 1 & reg == "East", .N]/samp[reg == "East", .N]]
  kmcf1[Demographic == "East Midlands", test_pos_rate := samp[cf1 == 1 & reg == "East Midlands", .N]/samp[reg == "East Midlands", .N]]
  kmcf1[Demographic == "London", test_pos_rate := samp[cf1 == 1 & reg == "London", .N]/samp[reg == "London", .N]]
  kmcf1[Demographic == "North West", test_pos_rate := samp[cf1 == 1 & reg == "North West", .N]/samp[reg == "North West", .N]]
  kmcf1[Demographic == "South East", test_pos_rate := samp[cf1 == 1 & reg == "South East", .N]/samp[reg == "South East", .N]]
  kmcf1[Demographic == "South West", test_pos_rate := samp[cf1 == 1 & reg == "South West", .N]/samp[reg == "South West", .N]]
  kmcf1[Demographic == "Yorkshire and The Humber", test_pos_rate := samp[cf1 == 1 & reg == "Yorkshire and The Humber", .N]/samp[reg == "Yorkshire and The Humber", .N]]
  
  
  ## Add overall crc free ----
  kmcf1[Demographic == "Overall", 
        crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~  1, data = samp, id = boot_id), time = 365)$surv]
  kmcf1[Demographic == "2019" |Demographic == "2020" | Demographic == "2021" | Demographic == "2022" | Demographic == "2023" |Demographic == "2024",
        crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~  year, data = samp, id = boot_id), time = 365)$surv]
  kmcf1[Demographic == "Female" | Demographic == "Male",  
        crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~  sex, data = samp, id = boot_id), time = 365)$surv]
  kmcf1[Demographic == "18-39" |Demographic == "40-49" | Demographic == "50-59" | Demographic == "60-69" | Demographic == "70-79" | Demographic == ">=80",
        crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~  agecat, data = samp, id = boot_id), time = 365)$surv]
  kmcf1[Demographic == "White" | Demographic == "Mixed" | Demographic == "Asian" | Demographic == "Black" | Demographic == "Others" | Demographic == "Unavailable",
        crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~ eth, data = samp, id = boot_id), time = 365)$surv]
  kmcf1[Demographic == "IMD 1 (Most deprived)" | Demographic == "IMD 2" | Demographic == "IMD 3" | Demographic == "IMD 4" | Demographic == "IMD 5 (Least deprived)" | Demographic == "IMD Unknown",
        crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~ imd, data = samp, id = boot_id), time = 365)$surv]
  kmcf1[Demographic == "East" | Demographic == "East Midlands" | Demographic == "London" | Demographic == "North West" | Demographic == "South East" | Demographic == "South West" | Demographic == "Yorkshire and The Humber",
        crc_free_total := summary(survfit(Surv(time = fu_days, event = crc_1y) ~ reg, data = samp, id = boot_id), time = 365)$surv]
  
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
  
  # Check overall results for this bootstrap iteration
  print(kmcf1[Demographic == "Overall"])
  
  # Save results
  kmcf1 <- melt(kmcf1, id.vars = c("Demographic"))
  setnames(kmcf1, "value", paste0("value", x))
  
  #now save all the tables for this iteration of the bootstrap loop
  tabcf1 <- as.data.table(t(kmcf1))
  remove(kmcf1)
  
  if (x == 1) {
    fwrite(tabcf1,
           file = "output/cf11/cf11_tabcf1_overall.csv")
  } else {
    tabcf1 <- tabcf1[3, ]
    fwrite(tabcf1,
           file = "output/cf11/cf11_tabcf1_overall.csv",
           append = TRUE,
           col.names = FALSE)
  }
  print(x)
}

boot_results <- fread("output/cf11/cf11_tabcf1_overall.csv")

saveRDS(boot_results,
        "output/cf11/cf11_tabcf1_overall.rds")

# Export HTML
print(
  xtable::xtable(boot_results, digits = 4),
  type = "html",
  file = "output/cf11/cf11_tabcf1_overall.html",
  include.rownames = FALSE
)
