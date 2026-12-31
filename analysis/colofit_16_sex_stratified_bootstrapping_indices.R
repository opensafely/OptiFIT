#COLOFIT OpenSafely External validation script for Net Benefit and impact on urgent cancer referrals -----
library(rms)
library(data.table)
library(survival)
library(xtable)
library(graphics)
library(here)
options(scipen = 1000000)
dir.create("output/cf16", recursive = TRUE, showWarnings = FALSE)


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


# Import data ----
cf_male <-readRDS("output/cf14/cf14_colofit_filtered_male.rds")
cf_male <- as.data.table(cf_male)

cf_female <-readRDS("output/cf15/cf15_colofit_filtered_female.rds")
cf_female <- as.data.table(cf_female)

var.names <- c("year", "agecat", "eth", "imd", "reg")

# Generate bootstrap indices ----
set.seed(123)
bsindices_male <- vector("list", 1000)
for (x in 1:1000) {
  bsindices_male[[x]] <- sample(
    1:nrow(cf_male),
    size = nrow(cf_male),
    replace = TRUE
  )
}

bsindices_female <- vector("list", 1000)
for (x in 1:1000) {
  bsindices_female[[x]] <- sample(
    1:nrow(cf_female),
    size = nrow(cf_female),
    replace = TRUE
  )
}

# Save indices ----
saveRDS(
  bsindices_male,
  "output/cf16/cf16_bs_indices_male.rds"
)
saveRDS(
  bsindices_female,
  "output/cf16/cf16_bs_indices_female.rds"
)