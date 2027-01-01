#COLOFIT OpenSafely External validation script for Net Benefit and impact on urgent cancer referrals -----
library(rms)
library(data.table)
library(survival)
library(xtable)
library(graphics)
library(here)
options(scipen = 1000000)
dir.create("output/cf13", recursive = TRUE, showWarnings = FALSE)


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
kmfit <- readRDS("output/cf8/cf8_fit10_performance_by_demographics.rds")
kmcf1 <- readRDS("output/cf8/cf8_cf1_performance_by_demographics.rds")
diff <- readRDS("output/cf12/cf12_difference_summary.rds")
fit.ci <- readRDS("output/cf12/cf12_fit10_bs_ci_overall.rds")
cf1.ci <- readRDS("output/cf12/cf12_cf1_bs_ci_overall.rds")

# Build table ----
kmfit <- kmfit[, c("Demographic",
                   "test_pos_rate",
                   "crc_prev",
                   "fn_rate",
                   "sens_rate",
                   "spec_rate")]
kmcf1 <- kmcf1[, c("Demographic",
                   "test_pos_rate",
                   "crc_prev",
                   "fn_rate",
                   "sens_rate",
                   "spec_rate")]
fit.ci <- fit.ci[, c("Demographic",
                     "test_pos_rate.CI_low",
                     "test_pos_rate.CI_high",
                     "crc_prev.CI_low",
                     "crc_prev.CI_high",
                     "fn_rate.CI_low",
                     "fn_rate.CI_high",
                     "sens_rate.CI_low",
                     "sens_rate.CI_high",
                     "spec_rate.CI_low",
                     "spec_rate.CI_high")]
cf1.ci <- cf1.ci[, c("Demographic",
                     "test_pos_rate.CI_low",
                     "test_pos_rate.CI_high",
                     "crc_prev.CI_low",
                     "crc_prev.CI_high",
                     "fn_rate.CI_low",
                     "fn_rate.CI_high",
                     "sens_rate.CI_low",
                     "sens_rate.CI_high",
                     "spec_rate.CI_low",
                     "spec_rate.CI_high")]


compci[, Demographic:=comp10$Demographic]

comp10 <- merge(comp10, compci, by = "Demographic")
