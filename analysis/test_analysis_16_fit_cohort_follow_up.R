# load libraries
library(data.table)
library("ggplot2")
library(xtable)
library(lubridate)
rnd <- function(x) as.integer(round(x / 10) * 10)
dir.create("output/ta14", recursive = TRUE, showWarnings = FALSE)
fu <- fread("output/dataset_follow_up.csv.gz")
fit <- readRDS("output/managed_data_4_crc.rds")
fitb <- readRDS("output/managed_data_5_complete_case.rds")


fu[, has_open_registration := factor(
  has_open_registration,
  levels = c("F", "T"),
  labels = c("FALSE", "TRUE")
)]

fu[, single_record_spans_1_year := factor(
  single_record_spans_1_year,
  levels = c("F", "T"),
  labels = c("FALSE", "TRUE")
)]

fu[, single_record_spans_2_years := factor(
  single_record_spans_2_years,
  levels = c("F", "T"),
  labels = c("FALSE", "TRUE")
)]

fu[, fu_full := n_registrations == 1 & single_record_spans_2_years == TRUE]
fu[, fu_fullopen := FALSE]

fu[
  n_registrations == 1 & (
    single_record_spans_2_years == TRUE |
      (earliest_registration_start <= as.IDate(
        as.Date(index_fit_date) - lubridate::years(1)
      ) & has_open_registration == TRUE)
  ),
  fu_fullopen := TRUE
]
fu[, fu_1y := n_registrations == 1 & single_record_spans_1_year == TRUE]
fu[, fu_1yopen := FALSE]
fu[
  n_registrations == 1 & (
    single_record_spans_2_years == TRUE |
      (earliest_registration_start <= as.IDate(
        as.Date(index_fit_date) - lubridate::years(1)
      ) & has_open_registration == TRUE)
  ),
  fu_1yopen := TRUE
]

#######################################################################################################
fit <- merge(
  fit,
  fu[, .(patient_id, fu_full, fu_fullopen, fu_1y, fu_1yopen, latest_registration_end)],
  by = "patient_id",
  all.x = TRUE
)

fit[, .N, keyby=fu_full]
fit[, .N, keyby=fu_fullopen]
fit[, .N, keyby=fu_1y]
fit[, .N, keyby=fu_1yopen]

fit[, .N, keyby = .(fu_full, fu_fullopen, fu_1y, fu_1yopen)][order(
  fu_full, fu_fullopen, fu_1y, fu_1yopen
)]

fit[
  fu_full == FALSE &
    fu_fullopen == FALSE &
    fu_1y == FALSE &
    fu_1yopen == FALSE,
  .N,
  keyby = death1y
]

fit[fu_full == FALSE & death1y == TRUE, .N]

##############################################################################################
fitb <- merge(
  fitb,
  fu[, .(patient_id, fu_full, fu_fullopen, fu_1y, fu_1yopen, latest_registration_end)],
  by = "patient_id",
  all.x = TRUE
)

fitb[, .N, keyby=fu_full]
fitb[, .N, keyby=fu_fullopen]
fitb[, .N, keyby=fu_1y]
fitb[, .N, keyby=fu_1yopen]

fitb[, .N, keyby = .(fu_full, fu_fullopen, fu_1y, fu_1yopen)][order(
  fu_full, fu_fullopen, fu_1y, fu_1yopen
)]

fitb[
  fu_full == FALSE &
    fu_fullopen == FALSE &
    fu_1y == FALSE &
    fu_1yopen == FALSE,
  .N,
  keyby = death1y
]

fitb[fu_full == FALSE & death1y == TRUE, .N]