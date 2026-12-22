# load libraries ----
library(data.table)
library("ggplot2")
library(xtable)
library(lubridate)
rnd <- function(x) as.integer(round(x / 10) * 10)
dir.create("output/ta16", recursive = TRUE, showWarnings = FALSE)
fit <- readRDS("output/managed_data_6_follow_up.rds")

# Create CF dataset ----
colofit <- copy(fit)
colofit[, sex := fifelse(sex == "male", 1L, 2L)]
colofit[, crc1y := as.integer(
  !is.na(crc_date) &
    crc_date >= fitdate &
    crc_date <= fitdate + 365.25
)]
fit[, .(fit = .N), keyby=crc1y]
colofit[, .(colofit = .N), keyby=crc1y]



setnames(colofit, c("fitage", "fitvalue", "crc1y", "patient_id", "fityear", "imd5"),
         c("age", "fit_value", "crc_1y", "id", "year", imd))