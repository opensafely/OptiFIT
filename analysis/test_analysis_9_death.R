# load libraries
library(data.table)
library("ggplot2")
library(xtable)
library(lubridate)
rnd <- function(x) as.integer(round(x / 10) * 10)
dir.create("output/ta9", recursive = TRUE, showWarnings = FALSE)
fit <- readRDS("output/managed_data_2_removed_zero_north_east_and_west_midlands.rds")


#death

fit[!is.na(ddate), .N]
fit[!is.na(ons_ddate), .N]

fit[!is.na(ddate) & is.na(ons_ddate), .N]
fit[is.na(ddate) & !is.na(ons_ddate), .N]

# Patients with both dates available
death_compare <- fit[
  !is.na(ddate) & !is.na(ons_ddate),
  .(
    ddate,
    ons_ddate,
    diff_days = as.integer(ddate - ons_ddate)
  )
]

# Summary
death_compare[, .(
  total = .N,
  same_date = sum(diff_days == 0),
  ddate_before_ons = sum(diff_days < 0),
  ddate_after_ons = sum(diff_days > 0)
)]

death_compare[, .(
  n = .N,
  median_days = median(diff_days),
  mean_days = mean(diff_days),
  min_days = min(diff_days),
  q25 = quantile(diff_days, 0.25),
  q75 = quantile(diff_days, 0.75),
  max_days = max(diff_days)
)]

death_compare[, abs_diff := abs(diff_days)]

death_compare[, .(
  same_day = sum(abs_diff == 0),
  within_1_day = sum(abs_diff <= 1),
  within_7_days = sum(abs_diff <= 7),
  within_30_days = sum(abs_diff <= 30),
  within_90_days = sum(abs_diff <= 90),
  within_180_days = sum(abs_diff <= 180),
  within_365_days = sum(abs_diff <= 365),
  more_than_365_days = sum(abs_diff > 365)
)]

death_compare[, diff_group := cut(
  abs_diff,
  breaks = c(-Inf, 0, 1, 7, 30, 90, 180, 365, Inf),
  labels = c(
    "Same date",
    "1 day",
    "2-7 days",
    "8-30 days",
    "31-90 days",
    "91-180 days",
    "181-365 days",
    ">365 days"
  )
)]

death_compare[, .(
  n = .N,
  pct = round(.N / nrow(death_compare) * 100, 1)
), by = diff_group][order(
  factor(diff_group, levels = levels(death_compare$diff_group))
)]

death_compare[, direction := fcase(
  diff_days == 0, "Same date",
  diff_days < 0, "GP earlier than ONS",
  diff_days > 0, "GP later than ONS"
)]

death_compare[, .(
  n = .N,
  pct = round(.N / nrow(death_compare) * 100, 1)
), by = direction]

death_compare[
  order(-abs_diff)
][1:20]

######################################
# Create ddate
setnames(fit, "ddate", "gp_ddate")
fit[!is.na(ons_ddate), ddate := ons_ddate]
fit[is.na(ons_ddate) & !is.na(gp_ddate), ddate := gp_ddate]

fit[, death1y := !is.na(ddate) &
      ddate <= as.IDate(as.Date(fitdate) %m+% lubridate::years(1))]


fit[!is.na(ddate) & ddate <= fitdate, .N]
death_fit <- fit[
  !is.na(ddate),
  .(
    ddate,
    fitdate,
    diff_days = as.integer(fitdate - ddate)
  )
]

death_fit[, diff_group := cut(
  diff_days,
  breaks = c(-Inf, -365, -180, -90, -30, -7, -1, 0, 7, 30, 90, 180, 365, Inf),
  labels = c(
    "FIT >365 days before death",
    "FIT 181-365 days before death",
    "FIT 91-180 days before death",
    "FIT 31-90 days before death",
    "FIT 8-30 days before death",
    "FIT 1-7 days before death",
    "Same day",
    "FIT 1-7 days after death",
    "FIT 8-30 days after death",
    "FIT 31-90 days after death",
    "FIT 91-180 days after death",
    "FIT 181-365 days after death",
    "FIT >365 days after death"
  )
)]

death_fit[, .(
  n = .N,
  pct = round(.N / nrow(death_fit) * 100, 2)
), by = diff_group][order(diff_group)]

death_fit[
  diff_days < 0
][order(diff_days)][1:30]

fit[
  !is.na(ddate) & ddate <= fitdate,
  .(
    n = .N,
    median_days = as.numeric(median(as.integer(fitdate - ddate))),
    max_days = max(as.integer(fitdate - ddate))
  ),
  by = fityear
][order(fityear)]

death_fit[, .(
  total = .N,
  before_fit = sum(diff_days > 0),
  same_day = sum(diff_days == 0),
  after_fit = sum(diff_days < 0),
  median_days = median(diff_days),
  mean_days = mean(diff_days),
  min_days = min(diff_days),
  max_days = max(diff_days)
)]

death_fit[diff_days > 0, .N, keyby=diff_days]

#few patients with fit after death should be excluded
fit <- fit[is.na(ddate) | ddate >= fitdate]

saveRDS(fit, "output/managed_data_3_death.rds")
#fit <- readRDS("managed_data_3_death.rds")