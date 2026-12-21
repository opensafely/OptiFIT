# load libraries
library(data.table)
library("ggplot2")
library(xtable)
library(lubridate)
rnd <- function(x) as.integer(round(x / 10) * 10)
dir.create("output/ta11", recursive = TRUE, showWarnings = FALSE)
fit <- readRDS("output/managed_data_4_crc.rds")

hbcheck <- copy(fit)

# 1. Data completeness
hbcheck[, .(
  total = .N,
  hb_date = sum(!is.na(index_hb_date)),
  hb_value = sum(!is.na(index_hb_value)),
  hb_comparator = sum(hb_comparator != ""),
  hb_lb = sum(!is.na(index_hb_lb)),
  hb_ub = sum(!is.na(index_hb_ub))
)]

# 2. Date and value completeness
hbcheck[!is.na(index_hb_date) & is.na(index_hb_value), .N]
hbcheck[!is.na(index_hb_value) & is.na(index_hb_date), .N]

# 3. Check date to FIT
hbcheck[, hb_fit_diff := as.integer(index_hb_date - fitdate)]
## Summary distribution
hbcheck[!is.na(hb_fit_diff), .(
  n = .N,
  min = min(hb_fit_diff),
  p1 = quantile(hb_fit_diff, 0.01),
  p5 = quantile(hb_fit_diff, 0.05),
  p25 = quantile(hb_fit_diff, 0.25),
  median = median(hb_fit_diff),
  mean = mean(hb_fit_diff),
  p75 = quantile(hb_fit_diff, 0.75),
  p95 = quantile(hb_fit_diff, 0.95),
  p99 = quantile(hb_fit_diff, 0.99),
  max = max(hb_fit_diff),
  sd = sd(hb_fit_diff)
)]

hbcheck[, hb_fit_group := factor(
  fcase(
    is.na(hb_fit_diff), "Missing",
    hb_fit_diff < -365, ">365 days before FIT",
    hb_fit_diff < -180, "181-365 days before FIT",
    hb_fit_diff < -90, "91-180 days before FIT",
    hb_fit_diff < -30, "31-90 days before FIT",
    hb_fit_diff < -7, "8-30 days before FIT",
    hb_fit_diff < 0, "1-7 days before FIT",
    hb_fit_diff == 0, "Same day",
    hb_fit_diff <= 14, "1-14 days after FIT",
    hb_fit_diff <= 365, "15-365 days after FIT",
    default = ">365 days after FIT"
  ),
  levels = c(
    "Missing",
    ">365 days before FIT",
    "181-365 days before FIT",
    "91-180 days before FIT",
    "31-90 days before FIT",
    "8-30 days before FIT",
    "1-7 days before FIT",
    "Same day",
    "1-14 days after FIT",
    "15-365 days after FIT",
    ">365 days after FIT"
  )
)]

hbcheck[, .(
  n = .N,
  pct = round(.N / nrow(hbcheck) * 100, 2)
), keyby = hb_fit_group]

# 4. Distribution of hb values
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

# 5. Categorise hb values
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
hbcheck[index_hb_value < 30, .N, keyby=index_hb_value]
hbcheck[index_hb_value < 30,
         .N, keyby = index_hb_code][order(-N)]
hbcheck[index_hb_value < 30 & index_hb_value > 0, .N, keyby=.(index_hb_value, index_hb_code)]         
hbcheck[index_hb_value > 250, .(
    index_hb_value,
    index_hb_code,
    hb_comparator,
    index_hb_lb,
    index_hb_ub
  ), keyby=index_hb_value]

# 6. Hb comparators
hbcheck[, .(
  n = .N,
  pct = round(.N / sum(.N) * 100, 2)
), keyby = hb_cat]

hbcheck[, .N, by = hb_comparator]

# 7. Lower reference bounds
hbcheck[!is.na(index_hb_lb), .(
  n = .N,
  min = min(index_hb_lb),
  median = median(index_hb_lb),
  mean = mean(index_hb_lb),
  max = max(index_hb_lb)
)]

# 8. Upper reference bounds
hbcheck[!is.na(index_hb_ub), .(
  n = .N,
  min = min(index_hb_ub),
  median = median(index_hb_ub),
  mean = mean(index_hb_ub),
  max = max(index_hb_ub)
)]

# 9. Reference-bound combinations
#hbcheck[, .N, by = .(index_hb_lb, index_hb_ub)][
#  order(index_hb_lb, index_hb_ub)]


# 10. Compare hb values against reference bounds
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


# 11. Potential unit anomalies
hbcheck[, hb_unit_flag := factor(
  fcase(
    is.na(index_hb_value), "Missing",
    index_hb_value <= 0, "Zero or negative - investigate",
    index_hb_value > 0 & index_hb_value < 30, "Potential g/dL or mmol/L",
    index_hb_value >= 30 & index_hb_value < 60, "Very low - investigate",
    index_hb_value >= 60 & index_hb_value <= 200, "Potential g/L",
    index_hb_value > 200 & index_hb_value <= 250, "High - investigate",
    index_hb_value > 250, "Extreme - investigate"
  ),
  levels = c(
    "Missing",
    "Zero or negative - investigate",
    "Potential g/dL or mmol/L",
    "Very low - investigate",
    "Potential g/L",
    "High - investigate",
    "Extreme - investigate"
  )
)]

hbcheck[, .(
  n = .N,
  pct = round(.N / sum(.N) * 100, 2)
), by = hb_unit_flag][order(-n)]
