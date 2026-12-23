# load libraries ----
library(data.table)
library("ggplot2")
library(xtable)
library(lubridate)
rnd <- function(x) as.integer(round(x / 10) * 10)
dir.create("output/ta15", recursive = TRUE, showWarnings = FALSE)
fu <- fread("output/dataset_follow_up.csv.gz")
fit <- readRDS("output/managed_data_5_managed_bloodtest.rds")

#Look at follow up ----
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

# Merge into fit ----
fit <- merge(
  fit,
  fu[, .(patient_id, earliest_registration_start, latest_registration_end)],
  by = "patient_id",
  all.x = TRUE
)

nrow(fit)
fit[!is.na(earliest_registration_start), .N]
fit[!is.na(earliest_registration_start) & earliest_registration_start < fitdate, .N]
fit[!is.na(earliest_registration_start) & earliest_registration_start == fitdate, .N]
fit[!is.na(earliest_registration_start) & earliest_registration_start > fitdate, .N]
fit[!is.na(latest_registration_end), .N]
fit[!is.na(latest_registration_end) & latest_registration_end > fitdate, .N]
fit[!is.na(latest_registration_end) & latest_registration_end == fitdate, .N]
fit[!is.na(latest_registration_end) & latest_registration_end < fitdate, .N]

# Set start and end ----
setnames(fit, c("earliest_registration_start", "latest_registration_end"), c("regstart", "regend"))
fit[, regend2 := regend]
fit[, regend2 := as.IDate(rep(NA_character_, .N))]
fit[is.na(regend2), regend2 := as.IDate(
  as.Date(fitdate) + lubridate::years(1)
)]
fit[, fu_date := pmin(
  ddate,
  crc_date,
  regend2,
  as.IDate(as.Date(fitdate) + lubridate::years(1)),
  na.rm = TRUE
)]
fit[, fu_days := as.integer(fu_date - fitdate)]

fit[, .(
  n = .N,
  missing = sum(is.na(fu_days)),
  min = min(fu_days, na.rm = TRUE),
  q1 = quantile(fu_days, 0.25, na.rm = TRUE),
  median = median(fu_days, na.rm = TRUE),
  mean = mean(fu_days, na.rm = TRUE),
  q3 = quantile(fu_days, 0.75, na.rm = TRUE),
  max = max(fu_days, na.rm = TRUE),
  sd = sd(fu_days, na.rm = TRUE)
)]

fit[is.na(fu_days), .(
  total = .N,
  missing_fitdate = sum(is.na(fitdate)),
  missing_fu_date = sum(is.na(fu_date)),
  missing_ddate = sum(is.na(ddate)),
  missing_crc_date = sum(is.na(crc_date)),
  missing_regend2 = sum(is.na(regend2))
)]

fit[, .(
  total = .N,
  missing_fu_days = sum(is.na(fu_days)),
  infinite_fu_days = sum(is.infinite(fu_days)),
  negative_fu_days = sum(fu_days < 0, na.rm = TRUE),
  zero_fu_days = sum(fu_days == 0, na.rm = TRUE)
)]

fit[fu_days > 366, .(
  fitdate,
  ddate,
  crc_date,
  regend2,
  fu_date,
  fu_days,
  max_allowed = as.IDate(
    as.Date(fitdate) + lubridate::years(1)
  )
)][order(-fu_days)]

sapply(
  fit[, .(fitdate, ddate, crc_date, regend2, fu_date)],
  class
)

fit[, cap_date := as.IDate(
  as.Date(fitdate) + lubridate::years(1)
)]

fit[, .(
  total = .N,
  exceeding_cap = sum(fu_date > cap_date, na.rm = TRUE),
  max_followup = max(fu_days, na.rm = TRUE)
)]

saveRDS(fit, "output/managed_data_6_follow_up.rds")
#fit <- readRDS("output/managed_data_6_follow_up.rds")
