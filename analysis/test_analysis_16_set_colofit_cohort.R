# load libraries ----
library(data.table)
library("ggplot2")
library(xtable)
library(lubridate)
rnd <- function(x) as.integer(round(x / 10) * 10)
dir.create("output/ta16", recursive = TRUE, showWarnings = FALSE)
fit <- readRDS("output/managed_data_6_follow_up.rds")

# Create CF dataset ----
colofit <- copy(fit)
colofit[, sex := fifelse(sex == "male", 1L, 2L)]
colofit[, crc1y := as.integer(
  !is.na(crc_date) &
    crc_date >= fitdate &
    crc_date <= fitdate + 365.25
)]
fit[, .(fit = .N), keyby=crc1y]
colofit[, .(colofit = .N), keyby=crc1y]

colofit[, regend2 := as.IDate(regend)]
colofit[is.na(regend2), regend2 := as.IDate(
  as.Date(fitdate) + 365.25
)]
colofit[, fu_date := pmin(
  ddate,
  crc_date,
  regend2,
  as.IDate(as.Date(fitdate) + 365.25),
  na.rm = TRUE
)]
colofit[, fu_days := as.integer(fu_date - fitdate)]

colofit[, imd := as.integer(factor(
  imd5,
  levels = c(
    "1 (most deprived)", "2", "3", "4",
    "5 (least deprived)", "unknown"
  )
))]
# 1	White
# 2	Mixed
# 3	Asian
# 4	Black
# 5	Others
# 6	Unavailable

colofit[, eth := as.integer(eth_grp)]
colofit[, .N, by = .(eth, eth_grp)][order(eth)]
# 1 = White
# 2 = Mixed
# 3 = Asian
# 4 = Black
# 5 = Others
# 6 = Unavailable

colofit[, reg := as.integer(region)]
colofit[, reg := match(
  as.character(region),
  c("East", "East Midlands", "London", "North West",
    "South East", "South West", "Yorkshire and The Humber")
)]
# 1	East
# 2	East Midlands
# 3	London
# 4	North West
# 5	South East
# 6	South West
# 7	Yorkshire and The Humber

setnames(colofit, c("fitage", "fitvalue", "crc1y", "patient_id", "fityear"),
         c("age", "fit_value", "crc_1y", "id", "year"))

saveRDS(colofit, "output/colofit.rds")

