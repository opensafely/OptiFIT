# load libraries
library(data.table)
library("ggplot2")
library(xtable)
library(lubridate)
rnd <- function(x) as.integer(round(x / 10) * 10)
dir.create("output/ta10", recursive = TRUE, showWarnings = FALSE)
fit <- readRDS("output/managed_data_3_death.rds")
crc <- data.table::fread(here::here("output", "dataset_crc.csv.gz"))

crc[, c("ons_crc", "crc_age", "crc_case") := NULL]

fit[crc, crc_date := i.crc_date, on = "patient_id"]

fit[is.na(crc_date), .N]
fit[crc_date < fitdate, .N]
fit <- fit[is.na(crc_date) | crc_date >= fitdate]
fit[, crc1y := !is.na(crc_date) &
      crc_date <= as.IDate(as.Date(fitdate) %m+% lubridate::years(1))]
fit[, .N, keyby=crc1y]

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


saveRDS(fit, "output/managed_data_4_crc.rds")
#fit <- readRDS("managed_data_4_crc.rds")

###################################################
#recreate table 1 with CRC

make_tab <- function(dt, var) {
  dt[, {
    n_false <- sum(fit10 == FALSE, na.rm = TRUE)
    n_true  <- sum(fit10 == TRUE, na.rm = TRUE)
    n_crc1y <- sum(crc1y == TRUE, na.rm = TRUE)
    n_death1y <- sum(death1y == TRUE, na.rm = TRUE)
    .(
      overall        = rnd(.N),
      overall_colpct = round(.N / nrow(dt) * 100, 1),
      fitn           = rnd(n_false),
      fitn_rowpct    = round(n_false / (n_false + n_true) * 100, 1),
      fitp           = rnd(n_true),
      fitp_rowpct    = round(n_true / (n_false + n_true) * 100, 1),
      crc1y          = rnd(n_crc1y),
      crc1y_rowpct   = round(n_crc1y / .N * 100, 1),
      death1y        = rnd(n_death1y),
      death1y_rowpct = round(n_death1y / .N * 100, 1)
    )
  }, keyby = var][
    , `:=`(variable = var, level = as.character(get(var)))
  ][
    , c("variable", "level", "overall", "overall_colpct",
        "fitn", "fitn_rowpct", "fitp", "fitp_rowpct",
        "crc1y", "crc1y_rowpct", "death1y", "death1y_rowpct"), with = FALSE
  ]
}

vars <- c("fityear", "gender", "age_cat", "region", "eth_grp", "imd5")

fit_all <- rbindlist(lapply(vars, make_tab, dt = fit))
total <- fit[, {
  n_false <- sum(fit10 == FALSE, na.rm = TRUE)
  n_true  <- sum(fit10 == TRUE, na.rm = TRUE)
  n_crc1y <- sum(crc1y == TRUE, na.rm = TRUE)
  n_death1y <- sum(death1y == TRUE, na.rm = TRUE)
  .(
    variable = "Total",
    level = "",
    overall = rnd(.N),
    overall_colpct = 100,
    fitn = rnd(n_false),
    fitn_rowpct = round(n_false / (n_false + n_true) * 100, 1),
    fitp = rnd(n_true),
    fitp_rowpct = round(n_true / (n_false + n_true) * 100, 1),
    crc1y = rnd(n_crc1y),
    crc1y_rowpct = round(n_crc1y / .N * 100, 1),
    death1y = rnd(n_death1y),
    death1y_rowpct = round(n_death1y / .N * 100, 1)
  )
}]

fit_all <- rbindlist(list(total, fit_all))
setnames(fit_all, c("variable", "overall", "overall_colpct", "fitn", "fitn_rowpct", "fitp", "fitp_rowpct", "crc1y", "crc1y_rowpct", "death1y", "death1y_rowpct"),
                   c("demographics", "study_pop", "colpct", "fit<10", "fitn_pct", "fit≥10", "fitp_pct", "crc", "crc_pct", "death", "death_pct"))
fit_all
print(
  xtable(fit_all),
  type = "html",
  include.rownames = FALSE,
  file = "output/ta10/ta10_demographic_table.html"
)



####################################
crc_death_compare <- fit[
  !is.na(crc_date) & !is.na(ddate),
  .(
    crc_date,
    ddate,
    diff_days = as.integer(crc_date - ddate)
  )
]

crc_death_compare[, .(
  total = .N,
  same_date = sum(diff_days == 0),
  crc_date_before_death = sum(diff_days < 0),
  crc_date_after_death = sum(diff_days > 0)
)]

crc_death_compare[, .(
  n = .N,
  median_days = median(diff_days),
  mean_days = mean(diff_days),
  min_days = min(diff_days),
  q25 = quantile(diff_days, 0.25),
  q75 = quantile(diff_days, 0.75),
  max_days = max(diff_days)
)]

crc_death_compare[, abs_diff := abs(diff_days)]

crc_death_compare[, .(
  same_day = sum(abs_diff == 0),
  within_1_day = sum(abs_diff <= 1),
  within_7_days = sum(abs_diff <= 7),
  within_30_days = sum(abs_diff <= 30),
  within_90_days = sum(abs_diff <= 90),
  within_180_days = sum(abs_diff <= 180),
  within_365_days = sum(abs_diff <= 365),
  more_than_365_days = sum(abs_diff > 365)
)]

crc_death_compare[, diff_group := cut(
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

crc_death_compare[, .(
  n = .N,
  pct = round(.N / nrow(crc_death_compare) * 100, 1)
), by = diff_group]

crc_death_compare[order(-abs_diff)][1:20]

crc_death_compare[diff_days >0, .N, keyby=diff_days]
