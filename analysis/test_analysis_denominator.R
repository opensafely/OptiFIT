# load libraries
library(data.table)
library("ggplot2")
library(xtable)

den <- fread("output/dataset_denominator.csv.gz")
cols <- grep("^denom_", names(den), value = TRUE)
den[, (cols) := lapply(.SD, factor,
                       levels = c("F", "T"),
                       labels = c("FALSE", "TRUE")),
    .SDcols = cols]

den[, gender := fifelse(
  sex == "female", "F",
  fifelse(sex == "male", "M", "I")
)]
den <- den[gender != "I"]

den[denom_2019 == TRUE, .N]
den[denom_2019 == TRUE, .N, keyby = sex]
den[denom_2019 == TRUE, .N, keyby = imd_2019]
den[denom_2019 == TRUE, .N, keyby = eth_sus2019]

den[denom_2024 == TRUE, .N]
den[denom_2024 == TRUE, .N, keyby = sex]
den[denom_2024 == TRUE, .N, keyby = imd_2024]
den[denom_2024 == TRUE, .N, keyby = eth_sus2024]




fit <- fread("output/dataset.csv.gz")