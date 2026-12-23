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

#plt
fit[plt == 0, `:=`(
  plt = NA_real_,
  pltdate = as.Date(NA)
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

saveRDS(fit, "output/managed_data_5_managed_bloodtest.rds")
#fit <- readRDS("output/managed_data_5_managed_bloodtest.rds")

fit[, .N, keyby=.(fit10, crc1y)]

################################################################
#recreate table 1
## load in denominator
den <- readRDS("output/ta5/ta5_denominator_by_year_filtered.rds")
setnames(den, "variable", "level")
den[, variable := NA_character_]
den[level == "Total", variable := "Total"]
den[level %in% as.character(2019:2024), variable := "fityear"]
den[level %in% c("F", "M"), variable := "gender"]
den[level %in% c("<40", "40-49", "50-59", "60-69", ">=70"),
    variable := "age_cat"]
den[level %in% c("White", "Mixed", "Asian", "Black", "Others", "Unavailable"),
    variable := "eth_grp"]
den[level %in% c("1 (most deprived)", "2", "3", "4", "5 (least deprived)", "unknown"),
    variable := "imd5"]
den[level %in% unique(fit$region), variable := "region"]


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

vars <- c("fityear", "gender", "age_cat", "eth_grp", "imd5", "region")


fit_all <- rbindlist(lapply(vars, function(v) make_tab(fit, v)))
total <- fit[, {
  n_false <- sum(fit10 == FALSE, na.rm = TRUE)
  n_true  <- sum(fit10 == TRUE, na.rm = TRUE)
  n_crc1y <- sum(crc1y == TRUE, na.rm = TRUE)
  n_death1y <- sum(death1y == TRUE, na.rm = TRUE)
  n_bld <- sum(bld == TRUE, na.rm = TRUE)
  
  .(
    variable = "Total",
    level = "Total",
    overall = rnd(.N),
    overall_colpct = 100,
    fitp = paste0(rnd(n_true), " (", round(n_true / (n_false + n_true) * 100, 1), "%)"),
    crc1y = paste0(rnd(n_crc1y), " (", round(n_crc1y / .N * 100, 1), "%)"),
    death1y = paste0(rnd(n_death1y), " (", round(n_death1y / .N * 100, 1), "%)"),
    bld = paste0(rnd(n_bld), " (", round(n_bld / .N * 100, 1), "%)")
  )
}]

fit_all <- rbindlist(list(total, fit_all))

final_table <- merge(
  den,
  fit_all,
  by = c("variable", "level"),
  all = TRUE,
  sort = FALSE
)
final_table[, overall_rowpct := round(
  as.numeric(gsub(",", "", sub(" \\(.*", "", overall))) /
    as.numeric(gsub(",", "", sub(" \\(.*", "", rowtotal))) * 100,
  1
)]

setcolorder(
  final_table,
  c(
    "variable",
    "level",
    "rowtotal",
    "overall",
    "overall_colpct",
    "overall_rowpct",
    "fitp",
    "crc1y",
    "death1y",
    "bld"
  )
)
setnames(final_table,
         c("variable", "level", "rowtotal", "overall", "overall_colpct", "overall_rowpct", "fitp", "crc1y", "death1y", "bld"),
         c("demographics", "level", "person-year (col%)", "study_pop", "col%", "row%", "fit≥10 (row%)",
           "crc (row%)", "death (row%)", "bld_available (row%)"))
print(
  xtable(final_table),
  type = "html",
  include.rownames = FALSE,
  file = "output/ta14/ta14_demographic_table_with_denominator_and_blood.html"
)







