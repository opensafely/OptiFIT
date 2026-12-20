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

crc_death_compare[diff_days >0, .N, keyby=diff_days]

#few crc occurs after death should be considered NA
fit[!is.na(crc_date) & !is.na(ddate) & crc_date > ddate, crc_date := as.Date(NA)]

saveRDS(fit, "output/managed_data_4_crc.rds")
#fit <- readRDS("output/managed_data_4_crc.rds")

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

