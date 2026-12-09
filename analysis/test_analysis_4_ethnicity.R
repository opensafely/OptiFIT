# load libraries
library(data.table)
library("ggplot2")
library(xtable)
library(here)
dir.create("output/ta4", recursive = TRUE, showWarnings = FALSE)
fit <- data.table::fread(here::here("output", "dataset.csv.gz"))
setkey(fit, patient_id)

fit[, eth_sus := match(
  eth_sus,
  c("A", "B", "C", "D", "E", "F", "G", "H",
    "J", "K", "L", "M", "N", "P", "R", "S")
)]


fit[, eth_sus5 := fcase(
  eth_sus %in% c(1, 2, 3), "White",
  eth_sus %in% c(4, 5, 6, 7), "Mixed",
  eth_sus %in% c(8, 9, 10, 11), "Asian",
  eth_sus %in% c(12, 13, 14), "Black",
  eth_sus %in% c(15, 16), "Others",
  default = NA_character_
)]

fit[, eth_gp5 := fcase(
  eth_gp %in% c(1, 2, 3), "White",
  eth_gp %in% c(4, 5, 6, 7), "Mixed",
  eth_gp %in% c(8, 9, 10, 11), "Asian",
  eth_gp %in% c(12, 13, 14), "Black",
  eth_gp %in% c(15, 16), "Others",
  default = NA_character_
)]

fit[, .N, keyby=eth_gp]
fit[, .N, keyby=eth_sus]
fit[, .N, keyby=eth_gp5]
fit[, .N, keyby=eth_sus5]

fit[, .(
  n         = .N,
  gp_only   = sum(!is.na(eth_gp5) &  is.na(eth_sus5)),
  sus_only  = sum( is.na(eth_gp5) & !is.na(eth_sus5)),
  both      = sum(!is.na(eth_gp5) & !is.na(eth_sus5)),
  neither   = sum( is.na(eth_gp5) &  is.na(eth_sus5))
)]
fit[, .(gp_complete  = round(mean(!is.na(eth_gp5)) * 100, 1),
        sus_complete = round(mean(!is.na(eth_sus5)) * 100, 1),
        either       = round(mean(!is.na(eth_gp5) | !is.na(eth_sus5)) * 100, 1))]

both <- fit[!is.na(eth_gp) & !is.na(eth_sus)]
both[, .(agree  = round(mean(eth_gp == eth_sus) * 100, 1))]
both[, .(agree  = round(mean(eth_gp5 == eth_sus5) * 100, 1))]

# cross-tab: rows = GP, columns = SUS
table(GP = both$eth_gp, SUS = both$eth_sus)
round(prop.table(table(GP = both$eth_gp, SUS = both$eth_sus), 1) * 100, 1)   # row %
table(GP = both$eth_gp5, SUS = both$eth_sus5)
round(prop.table(table(GP = both$eth_gp5, SUS = both$eth_sus5), 1) * 100, 1)   # row %

###################################################################
# agreement by GP group
both[, .(n = .N, agree = round(mean(eth_gp == eth_sus) * 100, 1)), keyby = eth_gp]

fit[, eth_gp_only  := eth_gp]
fit[, eth_sus_only := eth_sus]
fit[, eth_gp_first := fcoalesce(eth_gp, eth_sus)]   # GP, fill from SUS
fit[, eth_sus_first := fcoalesce(eth_sus, eth_gp)]  # SUS, fill from GP

s1 <- fit[, .N, keyby = eth_gp_only][,   strategy := "GP only"]
s2 <- fit[, .N, keyby = eth_sus_only][,  strategy := "SUS only"]
s3 <- fit[, .N, keyby = eth_gp_first][,  strategy := "GP first"]
s4 <- fit[, .N, keyby = eth_sus_first][, strategy := "SUS first"]

setnames(s1, "eth_gp_only",   "eth")
setnames(s2, "eth_sus_only",  "eth")
setnames(s3, "eth_gp_first",  "eth")
setnames(s4, "eth_sus_first", "eth")

strat <- rbind(s1, s2, s3, s4)
strat[, pct := round(N / sum(N) * 100, 1), by = strategy]
strat_wide <- dcast(strat, eth ~ strategy, value.var = c("N", "pct"), fill = 0)

strategies <- c("GP only", "SUS only", "GP first", "SUS first")

setcolorder(strat_wide, c("eth",
                    as.vector(rbind(paste0("N_",   strategies),
                                    paste0("pct_", strategies)))))
print(
  xtable(strat_wide),
  type = "html",
  include.rownames = FALSE,
  file = "output/ta4/ta4_ethnicity_strategies.html"
)

#################################################################################
# Agreement by GP 5-group ethnicity
both[, .(
  n = .N,
  agree = round(mean(eth_gp5 == eth_sus5) * 100, 1)
), keyby = eth_gp5]

# Create separate variables for each strategy
fit[, eth_gp5_only  := eth_gp5]
fit[, eth_sus5_only := eth_sus5]
fit[, eth_gp5_first := fcoalesce(eth_gp5, eth_sus5)]
fit[, eth_sus5_first := fcoalesce(eth_sus5, eth_gp5)]

# Counts by strategy
s5_1 <- fit[, .N, keyby = eth_gp5_only][, strategy := "GP only"]
s5_2 <- fit[, .N, keyby = eth_sus5_only][, strategy := "SUS only"]
s5_3 <- fit[, .N, keyby = eth_gp5_first][, strategy := "GP first"]
s5_4 <- fit[, .N, keyby = eth_sus5_first][, strategy := "SUS first"]

# Rename ethnicity columns consistently
setnames(s5_1, "eth_gp5_only", "eth")
setnames(s5_2, "eth_sus5_only", "eth")
setnames(s5_3, "eth_gp5_first", "eth")
setnames(s5_4, "eth_sus5_first", "eth")

# Combine strategies
strat5 <- rbindlist(list(s5_1, s5_2, s5_3, s5_4))

# Calculate percentages within each strategy
strat5[, pct := round(N / sum(N) * 100, 1), by = strategy]

# Convert to wide format
strat5_wide <- dcast(
  strat5,
  eth ~ strategy,
  value.var = c("N", "pct"),
  fill = 0
)


# Arrange columns
strategies5 <- c("GP only", "SUS only", "GP first", "SUS first")

setcolorder(
  strat5_wide,
  c("eth",
    as.vector(rbind(
      paste0("N_", strategies5),
      paste0("pct_", strategies5)
    )))
)

print(
  xtable(strat5_wide),
  type = "html",
  include.rownames = FALSE,
  file = "output/ta4/ta4_ethnicity5_strategies.html"
)