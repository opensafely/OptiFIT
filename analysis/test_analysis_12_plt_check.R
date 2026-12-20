# load libraries
library(data.table)
library("ggplot2")
library(xtable)
library(lubridate)
rnd <- function(x) as.integer(round(x / 10) * 10)
dir.create("output/ta12", recursive = TRUE, showWarnings = FALSE)
fit <- readRDS("output/managed_data_4_crc.rds")


pltcheck <- copy(fit)

pltcheck[, .N, by = .(index_plt_lb, index_plt_ub)][order(index_plt_lb, index_plt_ub)]

# 1. Data completeness
pltcheck[, .(
  total = .N,
  plt_date = sum(!is.na(index_plt_date)),
  plt_value = sum(!is.na(index_plt_value)),
  plt_comparator = sum(!is.na(plt_comparator) & plt_comparator != ""),
  plt_lb = sum(!is.na(index_plt_lb)),
  plt_ub = sum(!is.na(index_plt_ub))
)]

# 2. Date and value completeness
pltcheck[!is.na(index_plt_date) & is.na(index_plt_value), .N]
pltcheck[!is.na(index_plt_value) & is.na(index_plt_date), .N]

# 3. Distribution of platelet values
pltcheck[!is.na(index_plt_value), .(
  n = .N,
  min = min(index_plt_value),
  p1 = quantile(index_plt_value, 0.01),
  p5 = quantile(index_plt_value, 0.05),
  p25 = quantile(index_plt_value, 0.25),
  median = median(index_plt_value),
  mean = mean(index_plt_value),
  p75 = quantile(index_plt_value, 0.75),
  p95 = quantile(index_plt_value, 0.95),
  p99 = quantile(index_plt_value, 0.99),
  max = max(index_plt_value),
  sd = sd(index_plt_value)
)]

# 4. Categorise platelet values
pltcheck[, plt_cat := factor(
  fcase(
    is.na(index_plt_value), "Missing",
    index_plt_value < 10, "<10",
    index_plt_value < 50, "10-49",
    index_plt_value < 100, "50-99",
    index_plt_value < 150, "100-149",
    index_plt_value <= 400, "150-400",
    index_plt_value <= 450, "401-450",
    index_plt_value <= 600, "451-600",
    index_plt_value <= 1000, "601-1000",
    index_plt_value > 1000, ">1000"
  ),
  levels = c(
    "Missing", "<10", "10-49", "50-99", "100-149",
    "150-400", "401-450", "451-600", "601-1000", ">1000"
  )
)]

pltcheck[, .(
  n = .N,
  pct = round(.N / sum(.N) * 100, 2)
), keyby = plt_cat]

# 5. Platelet comparators
pltcheck[, .N, keyby = plt_comparator]

# 6. Lower reference bounds
pltcheck[!is.na(index_plt_lb), .(
  n = .N,
  min = min(index_plt_lb),
  median = median(index_plt_lb),
  mean = mean(index_plt_lb),
  max = max(index_plt_lb)
)]

# 7. Upper reference bounds
pltcheck[!is.na(index_plt_ub), .(
  n = .N,
  min = min(index_plt_ub),
  median = median(index_plt_ub),
  mean = mean(index_plt_ub),
  max = max(index_plt_ub)
)]

# 8. Compare platelet values against reference bounds
pltcheck[, plt_bound_status := fcase(
  is.na(index_plt_value), "Missing plt",
  is.na(index_plt_lb) | is.na(index_plt_ub), "Missing bounds",
  index_plt_value < index_plt_lb, "Below lower bound",
  index_plt_value > index_plt_ub, "Above upper bound",
  default = "Within bounds"
)]

pltcheck[, .(
  n = .N,
  pct = round(.N / sum(.N) * 100, 2)
), keyby = plt_bound_status]

# 9. Potential unit anomalies
pltcheck[, plt_unit_flag := fcase(
  is.na(index_plt_value), "Missing",
  index_plt_value <= 0, "Zero or negative - investigate",
  index_plt_value > 0 & index_plt_value < 10, "Very low - investigate",
  index_plt_value >= 10 & index_plt_value < 100, "Low - investigate",
  index_plt_value >= 100 & index_plt_value < 150, "Below typical range",
  index_plt_value >= 150 & index_plt_value <= 450, "Potential x10^9/L",
  index_plt_value > 450 & index_plt_value <= 1000, "High - investigate",
  index_plt_value > 1000 & index_plt_value <= 5000, "Very high - investigate",
  index_plt_value > 5000, "Extreme - investigate"
)]

pltcheck[, .(
  n = .N,
  pct = round(.N / sum(.N) * 100, 2)
), keyby = plt_unit_flag]

pltcheck[, .N, by = .(index_plt_lb, index_plt_ub)][order(index_plt_lb, index_plt_ub)]
