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

fit[, bld := (!is.na(mcv) & !is.na(plt))]

cf <- fit[!is.na(mcv) & !is.na(plt)]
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
    n_bld <- sum(bld == TRUE, na.rm = TRUE)
    
    .(
      overall        = rnd(.N),
      overall_colpct = round(.N / nrow(dt) * 100, 1),
      fitp = paste0(rnd(n_true), " (", round(n_true / (n_false + n_true) * 100, 1), "%)"),
      crc1y = paste0(rnd(n_crc1y), " (", round(n_crc1y / .N * 100, 1), "%)"),
      death1y = paste0(rnd(n_death1y), " (", round(n_death1y / .N * 100, 1), "%)"),
      bld = paste0(rnd(n_bld), " (", round(n_bld / .N * 100, 1), "%)")
    )
  }, keyby = var][
    , `:=`(variable = var, level = as.character(get(var)))
  ][
    , .(variable, level, overall, overall_colpct, fitp, crc1y, death1y, bld)
  ]
}

vars <- c("fityear", "gender", "age_cat", "region", "eth_grp", "imd5")


fit_all <- rbindlist(lapply(vars, function(v) make_tab(fit, v)))
total <- fit[, {
  n_false <- sum(fit10 == FALSE, na.rm = TRUE)
  n_true  <- sum(fit10 == TRUE, na.rm = TRUE)
  n_crc1y <- sum(crc1y == TRUE, na.rm = TRUE)
  n_death1y <- sum(death1y == TRUE, na.rm = TRUE)
  n_bld <- sum(bld == TRUE, na.rm = TRUE)
  
  .(
    variable = "Total",
    level = "",
    overall        = rnd(.N),
    overall_colpct = round(.N / nrow(dt) * 100, 1),
    fitp = paste0(rnd(n_true), " (", round(n_true / (n_false + n_true) * 100, 1), "%)"),
    crc1y = paste0(rnd(n_crc1y), " (", round(n_crc1y / .N * 100, 1), "%)"),
    death1y = paste0(rnd(n_death1y), " (", round(n_death1y / .N * 100, 1), "%)"),
    bld = paste0(rnd(n_bld), " (", round(n_bld / .N * 100, 1), "%)")
  )
}]

fit_all <- rbindlist(list(total, fit_all))
setnames(fit_all,
         c("variable", "overall", "overall_colpct", "fitp", "crc1y", "death1y", "bld"),
         c("demographics", "study_pop", "c%", "fit≥10", "crc", "death", "blood_available"))
fit_all
print(
  xtable(fit_all),
  type = "html",
  include.rownames = FALSE,
  file = "output/ta14/ta14_demographic_table.html"
)







