# load libraries
library(data.table)
library("ggplot2")
library(xtable)
library(lubridate)
dir.create("output/ta9", recursive = TRUE, showWarnings = FALSE)
fit <- readRDS("output/managed_data_2_removed_zero_north_east_and_west_midlands.rds")
crc <- data.table::fread(here::here("output", "dataset_crc.csv.gz"))

crc[, c("ons_crc", "crc_age", "crc_case") := NULL]

fit[crc, crc_date := i.crc_date, on = "patient_id"]

fit[is.na(crc_date), .N]
fit[crc_date < fitdate, .N]
fit <- fit[is.na(crc_date) | crc_date >= fitdate]
fit[, crc1y := !is.na(crc_date) &
      crc_date <= as.IDate(as.Date(fitdate) %m+% lubridate::years(1))]
fit[, .N, keyby=crc1y]
fit[crc1y==T, .N, keyby=fityear]
fit[crc1y==T, .N, keyby=gender]
fit[crc1y==T, .N, keyby=region]
fit[crc1y==T, .N, keyby=eth_grp]
fit[crc1y==T, .N, keyby=imd5]
fit[crc1y==T, .N, keyby=age_cat]
fit[crc1y==F & !is.na(crc_date), .N]

fit[, .(
  earliest_crc_date = min(crc_date, na.rm = TRUE),
  latest_crc_date = max(crc_date, na.rm = TRUE),
  earliest_fit_date = min(fitdate, na.rm = TRUE),
  latest_fit_date = max(fitdate, na.rm = TRUE)
)]

fit[crc1y == TRUE, .(
  earliest_crc_date = min(crc_date, na.rm = TRUE),
  latest_crc_date = max(crc_date, na.rm = TRUE)
)]
