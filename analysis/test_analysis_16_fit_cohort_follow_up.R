# load libraries
library(data.table)
library("ggplot2")
library(xtable)
library(lubridate)
rnd <- function(x) as.integer(round(x / 10) * 10)
dir.create("output/ta14", recursive = TRUE, showWarnings = FALSE)
fu <- fread("output/dataset_follow_up.csv.gz")
fit <- readRDS("output/managed_data_4_crc.rds")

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

fu[, fu := single_record_spans_2_years == TRUE]
fu[, fu2 := FALSE]
fu[
  single_record_spans_2_years == TRUE |
    (earliest_registration_start <= as.IDate(
      as.Date(index_fit_date) - lubridate::years(1)
    ) & has_open_registration == TRUE),
  fu2 := TRUE
]


fit <- merge(
  fit,
  fu[, .(patient_id, fu, fu2, latest_registration_end)],
  by = "patient_id",
  all.x = TRUE
)


