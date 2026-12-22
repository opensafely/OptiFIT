# load libraries
library(data.table)
library("ggplot2")
library(xtable)
library(lubridate)
rnd <- function(x) as.integer(round(x / 10) * 10)
dir.create("output/ta14", recursive = TRUE, showWarnings = FALSE)
fit <- readRDS("output/managed_data_4_crc.rds")

fit[, c("index_hb_code", "index_hb_ub", "index_hb_lb", "hb_comparator",
        "index_plt_code", "index_plt_ub", "index_plt_lb", "plt_comparator",
        "index_mcv_code", "index_mcv_ub", "index_mcv_lb", "mcv_comparator") := NULL]

setnames(fit,
         c("index_hb_date", "index_hb_value",
           "index_plt_date", "index_plt_value",
           "index_mcv_date", "index_mcv_value"),
         c("hbdate", "hb", "pltdate", "plt", "mcvdate", "mcv"))

#hb
fit[hb > 250, hb := hb/10]
fit[hb < 30, hb:= hb*10]
fit[hb > 250 | hb < 30, `:=`(
  hb = NA_real_,
  hbdate = as.Date(NA)
)]

#mcv
fit[mcv > 150 | mcv < 20, `:=`(
  mcv = NA_real_,
  mcvdate = as.Date(NA)
)]


#create a complete case cohort
fit[!is.na(mcv) & !is.na(plt), .(
  n = .N,
  pct = round(.N / nrow(fit) * 100, 1)
)]

fit <- fit[!is.na(mcv) & !is.na(plt)]
saveRDS(fit, "output/managed_data_5_complete_case.rds")
#fit <- readRDS("output/managed_data_5_blood_tests.rds")

##########################################################################################
fit[, .N, keyby=.(fit10, crc1y)]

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
  file = "output/ta14/ta14_demographic_table.html"
)







