# load libraries ----
library(data.table)
library("ggplot2")
library(xtable)
library(lubridate)
rnd <- function(x) as.integer(round(x / 10) * 10)
dir.create("output/ta16", recursive = TRUE, showWarnings = FALSE)
fit <- readRDS("output/managed_data_6_follow_up.rds")

# Manage CF dataset ----
colofit <- copy(fit)
colofit[, fityear := factor(fityear, levels = 2019:2024)]
colofit[, sex := factor(sex, levels = c("female", "male"))]

colofit[, agecat := cut(
  fitage,
  breaks = c(0, 40, 50, 60, 70, 80, Inf),
  labels = c("18-39", "40-49", "50-59", "60-69", "70-79", ">=80"),
  right = FALSE
)]
colofit[adjvalue < 4, adjvalue := 4]
colofit[, crc1y := as.integer(
  !is.na(crc_date) &
    crc_date >= fitdate &
    crc_date <= fitdate + 365.25
)]
fit[, .(fit = .N), keyby=crc1y]
colofit[, .(colofit = .N), keyby=crc1y]

colofit[, death1y := as.integer(
  !is.na(ddate) &
    ddate >= fitdate &
    ddate <= fitdate + 365.25
)]
fit[, .(fit = .N), keyby=death1y]
colofit[, .(colofit = .N), keyby=death1y]

colofit[, fit1y := as.IDate(
  as.Date(fitdate) + 365.25
)]

colofit[, fu_date := pmin(
  ddate,
  crc_date,
  regend,
  fit1y,
  na.rm = TRUE
)]

colofit[, fu_days := as.integer(fu_date - fitdate)]
colofit[, .(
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

# colofit[, imd := as.integer(factor(
#   imd5,
#   levels = c(
#     "1 (most deprived)", "2", "3", "4",
#     "5 (least deprived)", "unknown"
#   )
# ))]
# 1	White
# 2	Mixed
# 3	Asian
# 4	Black
# 5	Others
# 6	Unavailable

# colofit[, eth := as.integer(eth_grp)]
# colofit[, .N, by = .(eth, eth_grp)][order(eth)]
# 1 = White
# 2 = Mixed
# 3 = Asian
# 4 = Black
# 5 = Others
# 6 = Unavailable

# colofit[, reg := as.integer(region)]
# colofit[, reg := match(
#   as.character(region),
#   c("East", "East Midlands", "London", "North West",
#     "South East", "South West", "Yorkshire and The Humber")
# )]
# 1	East
# 2	East Midlands
# 3	London
# 4	North West
# 5	South East
# 6	South West
# 7	Yorkshire and The Humber

# Remember to use ADJVALUE****
setnames(colofit, c("fitage", "adjvalue", "crc1y", "patient_id", "fityear", "imd5", "eth_grp", "region"),
         c("age", "fit_value", "crc_1y", "id", "year", "imd", "eth", "reg"))
colofit[, .(
  N = .N,
  pct = round(.N / nrow(colofit) * 100, 1)
), by = .(fit10 = fifelse(fit_value < 10, "<10", ">=10"))]
colofit[, .N, keyby=fit10]

# Apply the algorithm ----
colofit[, bz := -0.6592014]
colofit[,a := 1.6685765*(age/100)^3 -13.9435406*(age/100)^3 * log(age/100)]
colofit[,f := -1.9965475*(fit_value/100)^(-0.5) - 0.2657153*(fit_value/100)^(-0.5)*log(fit_value/100)]
colofit[,p :=  0.9208493 *log(plt/100)]
colofit[,m := -3.9007829 * (mcv/100)]
colofit[,s := 0.4543275 *(sex == 1)]
colofit[,lp := a+f+p+m+s]
colofit[,colofit_surv_predict := 1 - exp(bz)^exp(a+f+p+m+s)]

# COLOFIT risk cut off groups----
colofit[, colo_group := "<0.25%"]
colofit[colofit_surv_predict >= 0.0025, colo_group := ">=0.25%"]
colofit[colofit_surv_predict >= 0.0064, colo_group := ">=0.64%"]
colofit[colofit_surv_predict >= 0.01, colo_group := ">=1%"]
colofit[colofit_surv_predict >= 0.03, colo_group := ">=3%"]
colofit[, colo_group := as.factor(colo_group)]

colofit[, c("cf0.25", "cf0.64", "cf1", "cf3") := FALSE]

colofit[colofit_surv_predict >= 0.0025, cf0.25 := TRUE]
colofit[colofit_surv_predict >= 0.0064, cf0.64 := TRUE]
colofit[colofit_surv_predict >= 0.01, cf1 := TRUE]
colofit[colofit_surv_predict >= 0.03, cf3 := TRUE]


# Create colofit cohort ----
saveRDS(colofit, "output/colofit.rds")
#colofit <- readRDS("output/colofit.rds")

# Create colofit with blood tests ----
colofit_filtered <- colofit[bld == TRUE]
colofit_filtered[, .N, keyby=fit10]

saveRDS(colofit_filtered, "output/colofit_filtered.rds")
#colofit_filtered <- readRDS("output/colofit_filtered.rds")

# Create demongraphic table with this ----
## Load denominator table ----
den <- readRDS("output/ta5/ta5_denominator_by_year_filtered.rds")
setnames(den, "variable", "level")
den[, variable := NA_character_]
den[level == "Total", variable := "Total"]
den[level %in% as.character(2019:2024), variable := "year"]
den[level %in% c("F", "M"), variable := "gender"]
den[level == "F", level := "female"]
den[level == "M", level := "male"]
den[level %in% c("18-39", "40-49", "50-59", "60-69", "70-79", ">=80"),
    variable := "agecat"]
den[level %in% c("White", "Mixed", "Asian", "Black", "Others", "Unavailable"),
    variable := "eth"]
den[level %in% c("1 (most deprived)", "2", "3", "4", "5 (least deprived)", "unknown"),
    variable := "imd"]
den[level %in% unique(colofit$reg), variable := "reg"]

## Create table function ----
make_tab <- function(dt, var) {
  dt[, {
    n_false <- sum(fit10 == FALSE, na.rm = TRUE)
    n_true  <- sum(fit10 == TRUE, na.rm = TRUE)
    n_crc1y <- sum(crc_1y == TRUE, na.rm = TRUE)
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

vars <- c("year", "sex", "agecat", "eth", "imd", "reg")

## Create table for all colofit ----
fit_all <- rbindlist(lapply(vars, function(v) make_tab(colofit, v)))
fit_all[variable == "sex", variable := "gender"]
total <- colofit[, {
  n_false <- sum(fit10 == FALSE, na.rm = TRUE)
  n_true  <- sum(fit10 == TRUE, na.rm = TRUE)
  n_crc1y <- sum(crc_1y == TRUE, na.rm = TRUE)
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
fit_all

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
  file = "output/ta16/ta16_colofit_demographic_table_with_denominator_and_blood.html"
)

## Create table for filtered colofit ----
fit_all_filtered <- rbindlist(lapply(vars, function(v) make_tab(colofit_filtered, v)))
fit_all_filtered[variable == "sex", variable := "gender"]
total_filtered <- colofit_filtered[, {
  n_false <- sum(fit10 == FALSE, na.rm = TRUE)
  n_true  <- sum(fit10 == TRUE, na.rm = TRUE)
  n_crc1y <- sum(crc_1y == TRUE, na.rm = TRUE)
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

fit_all_filtered <- rbindlist(list(total_filtered, fit_all_filtered))

final_table_filtered <- merge(
  den,
  fit_all_filtered,
  by = c("variable", "level"),
  all = TRUE,
  sort = FALSE
)
final_table_filtered[, overall_rowpct := round(
  as.numeric(gsub(",", "", sub(" \\(.*", "", overall))) /
    as.numeric(gsub(",", "", sub(" \\(.*", "", rowtotal))) * 100,
  1
)]

setcolorder(
  final_table_filtered,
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
setnames(final_table_filtered,
         c("variable", "level", "rowtotal", "overall", "overall_colpct", "overall_rowpct", "fitp", "crc1y", "death1y", "bld"),
         c("demographics", "level", "person-year (col%)", "study_pop", "col%", "row%", "fit≥10 (row%)",
           "crc (row%)", "death (row%)", "bld_available (row%)"))


print(
  xtable(final_table_filtered),
  type = "html",
  include.rownames = FALSE,
  file = "output/ta16/ta16_colofit_filtered_demographic_table_with_denominator_and_blood.html"
)


