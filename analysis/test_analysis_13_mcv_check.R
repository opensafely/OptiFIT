# load libraries
library(data.table)
library("ggplot2")
library(xtable)
library(lubridate)
rnd <- function(x) as.integer(round(x / 10) * 10)
dir.create("output/ta13", recursive = TRUE, showWarnings = FALSE)
fit <- readRDS("output/managed_data_4_crc.rds")

mcvcheck <- copy(fit)

mcvcheck[, .N, by = .(index_plt_lb, index_plt_ub)][order(index_plt_lb, index_plt_ub)]

# 1. Data completeness
mcvcheck[, .(
  total = .N,
  mcv_date = sum(!is.na(index_mcv_date)),
  mcv_value = sum(!is.na(index_mcv_value)),
  mcv_comparator = sum(!is.na(mcv_comparator) & mcv_comparator != ""),
  mcv_lb = sum(!is.na(index_mcv_lb)),
  mcv_ub = sum(!is.na(index_mcv_ub))
)]

# 2. Date and value completeness
mcvcheck[!is.na(index_mcv_date) & is.na(index_mcv_value), .N]
mcvcheck[!is.na(index_mcv_value) & is.na(index_mcv_date), .N]

# 3. Distribution of MCV values
mcvcheck[!is.na(index_mcv_value), .(
  n = .N,
  min = min(index_mcv_value),
  p1 = quantile(index_mcv_value, 0.01),
  p5 = quantile(index_mcv_value, 0.05),
  p25 = quantile(index_mcv_value, 0.25),
  median = median(index_mcv_value),
  mean = mean(index_mcv_value),
  p75 = quantile(index_mcv_value, 0.75),
  p95 = quantile(index_mcv_value, 0.95),
  p99 = quantile(index_mcv_value, 0.99),
  max = max(index_mcv_value),
  sd = sd(index_mcv_value)
)]

# 4. Categorise MCV values
mcvcheck[, mcv_cat := factor(
  fcase(
    is.na(index_mcv_value), "Missing",
    index_mcv_value < 50, "<50",
    index_mcv_value < 70, "50-69",
    index_mcv_value < 80, "70-79",
    index_mcv_value < 100, "80-99",
    index_mcv_value <= 110, "100-110",
    index_mcv_value <= 120, "111-120",
    index_mcv_value <= 150, "121-150",
    index_mcv_value > 150, ">150"
  ),
  levels = c(
    "Missing", "<50", "50-69", "70-79", "80-99",
    "100-110", "111-120", "121-150", ">150"
  )
)]

mcvcheck[, .(
  n = .N,
  pct = round(.N / sum(.N) * 100, 2)
), keyby = mcv_cat]

# 5. MCV comparators
mcvcheck[, .N, by = mcv_comparator][order(-N)]

# 6. Lower reference bounds
mcvcheck[!is.na(index_mcv_lb), .(
  n = .N,
  min = min(index_mcv_lb),
  median = median(index_mcv_lb),
  mean = mean(index_mcv_lb),
  max = max(index_mcv_lb)
)]

# 7. Upper reference bounds
mcvcheck[!is.na(index_mcv_ub), .(
  n = .N,
  min = min(index_mcv_ub),
  median = median(index_mcv_ub),
  mean = mean(index_mcv_ub),
  max = max(index_mcv_ub)
)]

# 8. Compare MCV values against reference bounds
mcvcheck[, mcv_bound_status := fcase(
  is.na(index_mcv_value), "Missing MCV",
  is.na(index_mcv_lb) | is.na(index_mcv_ub), "Missing bounds",
  index_mcv_value < index_mcv_lb, "Below lower bound",
  index_mcv_value > index_mcv_ub, "Above upper bound",
  default = "Within bounds"
)]

mcvcheck[, .(
  n = .N,
  pct = round(.N / sum(.N) * 100, 2)
), by = mcv_bound_status][order(-n)]

# 9. Potential unit anomalies
mcvcheck[, mcv_unit_flag := fcase(
  is.na(index_mcv_value), "Missing",
  index_mcv_value <= 0, "Zero or negative - investigate",
  index_mcv_value > 0 & index_mcv_value < 20, "Very low - investigate",
  index_mcv_value >= 20 & index_mcv_value < 50, "Low - investigate",
  index_mcv_value >= 50 & index_mcv_value < 80, "Below typical range",
  index_mcv_value >= 80 & index_mcv_value <= 100, "Potential fL - typical range",
  index_mcv_value > 100 & index_mcv_value <= 120, "High - investigate",
  index_mcv_value > 120 & index_mcv_value <= 200, "Very high - investigate",
  index_mcv_value > 200, "Extreme - investigate"
)]

mcvcheck[, .(
  n = .N,
  pct = round(.N / sum(.N) * 100, 2)
), by = mcv_unit_flag][order(-n)]

# 10. Reference-bound combinations
mcvcheck[, .N, by = .(index_mcv_lb, index_mcv_ub)][
  order(index_mcv_lb, index_mcv_ub)
]
