# load libraries
library(data.table)
library("ggplot2")
library(xtable)
library(lubridate)
rnd <- function(x) as.integer(round(x / 10) * 10)
dir.create("output/ta14", recursive = TRUE, showWarnings = FALSE)
fu <- fread("output/dataset_follow_up.csv.gz")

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

fu[, .N, keyby=n_registrations]
fu[, .N, keyby=has_open_registration]
fu[, .N, keyby=single_record_spans_1_year]
fu[, .N, keyby=single_record_spans_2_years]

fu[, .(
  n = .N,
  spans_1_year = sum(single_record_spans_1_year == "TRUE"),
  spans_1_year_pct = round(
    mean(single_record_spans_1_year == "TRUE") * 100, 1
  ),
  spans_2_years = sum(single_record_spans_2_years == "TRUE"),
  spans_2_years_pct = round(
    mean(single_record_spans_2_years == "TRUE") * 100, 1
  )
), by = n_registrations][order(n_registrations)]

fu[n_registrations == 1 & single_record_spans_2_years == TRUE, .N]
fu[n_registrations == 1 & single_record_spans_1_year == TRUE, .N]
fu[
  single_record_spans_1_year == TRUE |
    (earliest_registration_start <= as.IDate(
      as.Date(index_fit_date) - lubridate::years(1)
    ) & has_open_registration == TRUE),
  .N
]
fu[
  single_record_spans_2_years == TRUE |
    (earliest_registration_start <= as.IDate(
      as.Date(index_fit_date) - lubridate::years(1)
    ) & has_open_registration == TRUE),
  .N
]
