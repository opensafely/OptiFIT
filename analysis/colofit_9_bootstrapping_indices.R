#COLOFIT OpenSafely External validation script for Net Benefit and impact on urgent cancer referrals -----
library(rms)
library(data.table)
library(survival)
library(xtable)
library(graphics)
library(here)
options(scipen = 1000000)
dir.create("output/cf9", recursive = TRUE, showWarnings = FALSE)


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


#Import data ----
colofit <-readRDS("output/colofit_filtered.rds")
colofit<-as.data.table(colofit)

var.names <- c("year", "sex",  "agecat", "eth", "imd", "reg")

# Generate bootstrap indices ----
set.seed(123)
bootstrap_indices <- vector("list", 1000)
for (x in 1:1000) {
  bootstrap_indices[[x]] <- sample(
    1:nrow(colofit),
    size = nrow(colofit),
    replace = TRUE
  )
}
saveRDS(
  bootstrap_indices,
  "output/cf9/cf9_bootstrap_indices.rds"
)
