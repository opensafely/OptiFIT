# load libraries
library(data.table)
library("ggplot2")
library(xtable)
library(here)

fit <- data.table::fread(here::here("output", "dataset.csv.gz"))
setkey(fit, patient_id)

eth_codes <- fread(here("codelists", "opensafely-ethnicity-snomed-0removed.csv"))
lab <- unique(eth_codes[, .(Label_16, Grouping_16)])
sus_letters <- c("A","B","C","D","E","F","G","H","J","K","L","M","N","P","R","S")
lab[, eth := sus_letters[as.integer(Grouping_16)]]
fit[lab, ethnicity_gp_code := i.eth, on = .(ethnicity_gp = Label_16)]


fit[, eth_sus := fcase(
  ethnicity_sus %in% c("A", "B", "C"), "White",
  ethnicity_sus %in% c("D", "E", "F", "G"), "Mixed",
  ethnicity_sus %in% c("H", "J", "K", "L"), "Asian",
  ethnicity_sus %in% c("M", "N", "P"), "Black",
  ethnicity_sus %in% c("R", "S", "Z"), "Others",
  default = NA_character_
)]

fit[, eth_gp := fcase(
  ethnicity_gp_code %in% c("A", "B", "C"), "White",
  ethnicity_gp_code %in% c("D", "E", "F", "G"), "Mixed",
  ethnicity_gp_code %in% c("H", "J", "K", "L"), "Asian",
  ethnicity_gp_code %in% c("M", "N", "P"), "Black",
  ethnicity_gp_code %in% c("R", "S", "Z"), "Others",
  default = NA_character_
)]
fit[, .N, keyby=eth_gp]
fit[, .N, keyby=eth_sus]

fit[, .(
  n         = .N,
  gp_only   = sum(!is.na(eth_gp) &  is.na(eth_sus)),
  sus_only  = sum( is.na(eth_gp) & !is.na(eth_sus)),
  both      = sum(!is.na(eth_gp) & !is.na(eth_sus)),
  neither   = sum( is.na(eth_gp) &  is.na(eth_sus))
)]
fit[, .(gp_complete  = round(mean(!is.na(eth_gp)) * 100, 1),
        sus_complete = round(mean(!is.na(eth_sus)) * 100, 1),
        either       = round(mean(!is.na(eth_gp) | !is.na(eth_sus)) * 100, 1))]

both <- fit[!is.na(eth_gp) & !is.na(eth_sus)]
both[, .(agree  = round(mean(eth_gp == eth_sus) * 100, 1))]

# cross-tab: rows = GP, columns = SUS
table(GP = both$eth_gp, SUS = both$eth_sus)
round(prop.table(table(GP = both$eth_gp, SUS = both$eth_sus), 1) * 100, 1)   # row %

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
  file = "output/tbl_compare_ethnicity_strategies.html"
)

