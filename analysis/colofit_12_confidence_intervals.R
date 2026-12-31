#COLOFIT OpenSafely External validation script for Net Benefit and impact on urgent cancer referrals -----
library(rms)
library(data.table)
library(survival)
library(xtable)
library(graphics)
library(here)
options(scipen = 1000000)
dir.create("output/cf12", recursive = TRUE, showWarnings = FALSE)


##Custom functions ----

ci.colbind <- function(dt, or, x, y, newvar, dp = 2, sep = "-"){
  dt[, (newvar) := paste0(format(round(get(or), digits = dp), nsmall = dp, trim = T), 
                          " (", 
                          format(round(get(x), digits = dp), nsmall = dp, trim = T), 
                          sep,
                          format(round(get(y), digits = dp), nsmall = dp, trim = T), 
                          ")")]
  dt[, c(or, x, y) := NULL]
}


fit10 <- readRDS("output/cf10/cf10_tabfit10_overall.rds")
cf1 <- readRDS("output/cf11/cf11_tabcf1_overall.rds")

# Manage data ----
newcolnames <- paste0(fit10[1], "_", fit10[2])
setnames(fit10, newcolnames)
fit10 <- fit10[-c(1,2),]
fit10 <- fit10[, lapply(.SD, as.numeric)]

newcolnames <- paste0(cf1[1], "_", cf1[2])
setnames(cf1, newcolnames)
cf1 <- cf1[-c(1,2),]
cf1 <- cf1[, lapply(.SD, as.numeric)]

# Add bootstrap iteration number
fit10[, iteration := .I]
cf1[, iteration := .I]

# Missed CRC and referral saved ----
# Extract required variables, retaining iteration
fit10diff <- fit10[
  , c("iteration", grep("_(fn_rate|test_pos_rate)$", names(fit10), value = TRUE)),
  with = FALSE
]

cf1diff <- cf1[
  , c("iteration", grep("_(fn_rate|test_pos_rate)$", names(cf1), value = TRUE)),
  with = FALSE
]

## Quick check ----
## Check number of bootstrap iterations
nrow(fit10diff)
nrow(cf1diff)

## Check iteration numbers
identical(fit10diff$iteration, cf1diff$iteration)

## Check variable names and order
identical(names(fit10diff), names(cf1diff))

## Calculate differences between CF1 and FIT10 ----
diff <- data.table(iteration = fit10diff$iteration)

for (v in names(fit10diff)[-1]) {
  
  # Difference as a proportion
  diff[, (v) := cf1diff[[v]] - fit10diff[[v]]]
  
  # Difference per 100,000 patients
  diff[, (paste0(v, "_100000")) := get(v) * 100000]
}

## Summarise bootstrap differences ----
diff_summary <- rbindlist(
  lapply(names(diff)[-1], function(v) {
    data.table(
      variable = v,
      mean = mean(diff[[v]], na.rm = TRUE),
      lci = quantile(diff[[v]], 0.025, na.rm = TRUE),
      uci = quantile(diff[[v]], 0.975, na.rm = TRUE)
    )
  })
)

## Save diff ----
print(
  xtable::xtable(diff, digits = 4),
  type = "html",
  file = "output/cf12/cf12_difference_between_cf1_and_fit10.html",
  include.rownames = FALSE
)

## Save diff_summary ----
saveRDS(diff_summary,
        "output/cf12/cf12_difference_summary.rds")

print(
  xtable::xtable(diff_summary, digits = 4),
  type = "html",
  file = "output/cf12/cf12_difference_summary.html",
  include.rownames = FALSE
)

# Mean, LCI, UCI ----
## long version aka mean, lci, uci as columns, variables as rows ----
fit10bstab <- fit10[, {
  m <- sapply(.SD, mean, na.rm = T)
  l <- sapply(.SD, quantile, probs = 0.025, na.rm = T)
  u <- sapply(.SD, quantile, probs = 0.975, na.rm = T)
  data.table(variable = names(m), mean = m, CI_low = l, CI_high = u)
}, .SDcols = ! "iteration"]

cf1bstab <- cf1[, {
  m <- sapply(.SD, mean, na.rm = T)
  l <- sapply(.SD, quantile, probs = 0.025, na.rm = T)
  u <- sapply(.SD, quantile, probs = 0.975, na.rm = T)
  data.table(variable = names(m), mean = m, CI_low = l, CI_high = u)
}, .SDcols = ! "iteration"]

## to match columns, would need demographics as rows and variables as columns ----
fit10bstab[, Demographic := sub("_.*", "", variable)]
fit10bstab[, variable := sub("^[^_]*_", "", variable)]
setcolorder(fit10bstab, "Demographic")

cf1bstab[, Demographic := sub("_.*", "", variable)]
cf1bstab[, variable := sub("^[^_]*_", "", variable)]
setcolorder(cf1bstab, "Demographic")

## reshape table to long ----
fit10bstablong <- melt(
  fit10bstab,
  id.vars = c("Demographic", "variable"),
  measure.vars = c("mean", "CI_low", "CI_high"),
  variable.name = "stat",
  value.name = "value"
)

cf1bstablong <- melt(
  cf1bstab,
  id.vars = c("Demographic", "variable"),
  measure.vars = c("mean", "CI_low", "CI_high"),
  variable.name = "stat",
  value.name = "value"
)

## Create combined column names for dcast ----
fit10bstablong[, var_stat := paste(variable, stat, sep = ".")]
fit10bstablong[, Demographic := factor(Demographic, levels = unique(Demographic))]
fit10bstablong[, variable := factor(variable, levels = unique(variable))]
setorder(fit10bstablong, Demographic, variable, stat)
fit10bstablong[, var_stat := factor(var_stat, levels = unique(var_stat))]

cf1bstablong[, var_stat := paste(variable, stat, sep = ".")]
cf1bstablong[, Demographic := factor(Demographic, levels = unique(Demographic))]
cf1bstablong[, variable := factor(variable, levels = unique(variable))]
setorder(cf1bstablong, Demographic, variable, stat)
cf1bstablong[, var_stat := factor(var_stat, levels = unique(var_stat))]

## Remove means as only interested in the CI ----
fit10bstablong <- fit10bstablong[stat != "mean", ]
fit10bswide <- dcast(
  fit10bstablong,
  Demographic ~ var_stat,
  value.var = "value",
  sep = "."
)

cf1bstablong <- cf1bstablong[stat != "mean", ]
cf1bswide <- dcast(
  cf1bstablong,
  Demographic ~ var_stat,
  value.var = "value",
  sep = "."
)

## Save outputs ----
# FIT10
saveRDS(fit10bswide,
        "output/cf12/cf12_fit10_bs_ci_overall.rds")
print(
  xtable::xtable(fit10bswide, digits = 4),
  type = "html",
  file = "output/cf12/cf12_fit10_bs_ci_overall.html",
  include.rownames = FALSE
)

# CF1
saveRDS(cf1bswide,
        "output/cf12/cf12_cf1_bs_ci_overall.rds")
print(
  xtable::xtable(cf1bswide, digits = 4),
  type = "html",
  file = "output/cf12/cf12_cf1_bs_ci_overall.html",
  include.rownames = FALSE
)
