# load libraries
library(data.table)
library("ggplot2")
library(xtable)
library(lubridate)
rnd <- function(x) as.integer(round(x / 10) * 10)
dir.create("output/ta11", recursive = TRUE, showWarnings = FALSE)
fit <- readRDS("output/managed_data_4_crc.rds")

hbcheck <- copy(fit)

hbcheck[, .(
  total = .N,
  hb_date = sum(!is.na(index_hb_date)),
  hb_value = sum(!is.na(index_hb_value)),
  hb_comparator = sum(hb_comparator != ""),
  hb_lb = sum(!is.na(index_hb_lb)),
  hb_ub = sum(!is.na(index_hb_ub))
)]

hbcheck[!is.na(index_hb_date) & is.na(index_hb_value), .N]
hbcheck[!is.na(index_hb_value) & is.na(index_hb_date), .N]

hbcheck[!is.na(index_hb_value), .(
  n = .N,
  min = min(index_hb_value),
  p1 = quantile(index_hb_value, 0.01),
  p5 = quantile(index_hb_value, 0.05),
  p25 = quantile(index_hb_value, 0.25),
  median = median(index_hb_value),
  mean = mean(index_hb_value),
  p75 = quantile(index_hb_value, 0.75),
  p95 = quantile(index_hb_value, 0.95),
  p99 = quantile(index_hb_value, 0.99),
  max = max(index_hb_value),
  sd = sd(index_hb_value)
)]

hbcheck[, hb_cat := factor(
  fcase(
    is.na(index_hb_value), "Missing",
    index_hb_value < 30, "<30",
    index_hb_value < 60, "30-59",
    index_hb_value < 100, "60-99",
    index_hb_value < 120, "100-119",
    index_hb_value <= 180, "120-180",
    index_hb_value <= 200, "181-200",
    index_hb_value <= 250, "201-250",
    index_hb_value > 250, ">250"
  ),
  levels = c(
    "Missing", "<30", "30-59", "60-99", "100-119",
    "120-180", "181-200", "201-250", ">250"
  )
)]

hbcheck[, .(
  n = .N,
  pct = round(.N / sum(.N) * 100, 2)
), keyby = hb_cat]

hbcheck[, .N, by = hb_comparator]

hbcheck[!is.na(index_hb_lb), .(
  n = .N,
  min = min(index_hb_lb),
  median = median(index_hb_lb),
  mean = mean(index_hb_lb),
  max = max(index_hb_lb)
)]

hbcheck[!is.na(index_hb_ub), .(
  n = .N,
  min = min(index_hb_ub),
  median = median(index_hb_ub),
  mean = mean(index_hb_ub),
  max = max(index_hb_ub)
)]

#hbcheck[, .N, by = .(index_hb_lb, index_hb_ub)][order(index_hb_lb, index_hb_ub)]

hbcheck[, hb_bound_status := fcase(
  is.na(index_hb_value), "Missing Hb",
  is.na(index_hb_lb) | is.na(index_hb_ub), "Missing bounds",
  index_hb_value < index_hb_lb, "Below lower bound",
  index_hb_value > index_hb_ub, "Above upper bound",
  default = "Within bounds"
)]

hbcheck[, .(
  n = .N,
  pct = round(.N / sum(.N) * 100, 2)
), by = hb_bound_status][order(-n)]

#hbcheck[
#  hb_bound_status %in% c("Below lower bound", "Above upper bound"),
#  .(
#    index_hb_value,
#    hb_comparator,
#    index_hb_lb,
#    index_hb_ub,
#    index_hb_date
#  )
#][order(index_hb_value)]

hbcheck[, hb_unit_flag := fcase(
  is.na(index_hb_value), "Missing",
  index_hb_value > 0 & index_hb_value < 20, "Potential g/dL or mmol/L",
  index_hb_value >= 20 & index_hb_value < 60, "Very low - investigate",
  index_hb_value >= 60 & index_hb_value <= 200, "Potential g/L",
  index_hb_value > 200 & index_hb_value <= 500, "High - investigate",
  index_hb_value > 500, "Extreme - investigate"
)]

hbcheck[, .(
  n = .N,
  pct = round(.N / sum(.N) * 100, 2)
), by = hb_unit_flag][order(-n)]

#hbcheck[
#  !is.na(index_hb_value) &
#    !is.na(index_hb_lb) &
#    !is.na(index_hb_ub),
# .(
#   index_hb_value,
#    index_hb_lb,
#    index_hb_ub,
#    value_lb_ratio = index_hb_value / index_hb_lb,
#    value_ub_ratio = index_hb_value / index_hb_ub
#  )
#]
