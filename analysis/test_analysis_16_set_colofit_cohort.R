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
#colofit[, sex := fifelse(sex == "male", 1L, 2L)]
colofit[adjvalue < 4, adjvalue := 4]
colofit[, crc1y := as.integer(
  !is.na(crc_date) &
    crc_date >= fitdate &
    crc_date <= fitdate + 365.25
)]
fit[, .(fit = .N), keyby=crc1y]
colofit[, .(colofit = .N), keyby=crc1y]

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
setnames(colofit, c("fitage", "adjvalue", "age_cat", "crc1y", "patient_id", "fityear", "imd5", "eth_grp", "region"),
         c("age", "fit_value", "agecat", "crc_1y", "id", "year", "imd", "eth", "reg"))
colofit[, .(
  N = .N,
  pct = round(.N / nrow(colofit) * 100, 1)
), by = .(fit10 = fifelse(fit_value < 10, "<10", ">=10"))]
colofit[, .N, keyby=fit10]


# Create colofit cohort ----
saveRDS(colofit, "output/colofit.rds")
#colofit <- readRDS("output/colofit.rds")

# Create colofit with blood tests ----
colofit_filtered <- colofit[bld == TRUE]
colofit_filtered[, .N, keyby=fit10]

saveRDS(colofit_filtered, "output/colofit_filtered.rds")
#colofit_filtered <- readRDS("output/colofit_filtered.rds")

