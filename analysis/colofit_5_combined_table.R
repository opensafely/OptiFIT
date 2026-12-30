#COLOFIT -----

#Please refer to supporting document to ensure data set up is appropriate 

#Packages ----
#Installation
library(pROC)
library(rlang)
library(rms)
library(Hmisc)
library(ggplot2)
library(data.table)
library(survival)
library(xtable)
library(here)
library(epitools)
library(sjPlot)
library(lmtest)
library(bit64)
library(multcomp)
library(broom)
dir.create("output/cf5", recursive = TRUE, showWarnings = FALSE)


# COLOFIT: Combine validation results ----
cstat <- readRDS("output/cf2/cf2_cstat.rds")
tabis <- readRDS("output/cf3/cf3_calibration.rds")
taboe <- readRDS("output/cf4/cf4_obs_exp.rds")

# Check column names
names(cstat)
names(tabis)
names(taboe)

setnames(cstat, "c_stat", "cstat")

# Merge using both demographic and category
combined <- merge(
  cstat,
  tabis,
  by = c("Demographic", "Category"),
  all = TRUE
)

combined <- merge(
  combined,
  taboe,
  by = c("Demographic", "Category"),
  all = TRUE
)

# Exponentiated calibration intercept
combined[, exp.int := exp(intercept)]

# Set demographic order
combined[, Demographic := factor(
  Demographic,
  levels = c(
    "Overall", "year", "sex", "agecat", "eth", "imd", "reg"))]

# Set category order within each demographic
combined[, Category := factor(
  as.character(Category),
  levels = c(
    "Overall",
    "2019", "2020", "2021", "2022", "2023", "2024",
    "female", "male",
    "18-39", "40-49", "50-59", "60-69", "70-79", ">=80",
    "White", "Mixed", "Asian", "Black", "Others", "Unavailable",
    "1 (most deprived)", "2", "3", "4", "5 (least deprived)", "unknown",
    "East", "East Midlands", "London", "North West", "South East", "South West", "Yorkshire and The Humber"
  )
)]

setorder(combined, Demographic, Category)

# Arrange columns
setcolorder(
  combined,
  c(
    "Demographic", "Category", "N", "cstat", "cs.lci", "cs.uci",
    "intercept", "int.lci", "int.uci", "slope", "slo.lci", "slo.uci",
    "obs", "se", "exp", "exp.int", "oe", "oe.lci", "oe.uci"
  )
)

# Save results
saveRDS(combined, "output/cf5/cf5_combined_table.rds")

# Export HTML
print(
  xtable::xtable(combined, digits = 4),
  type = "html",
  file = "output/cf5/cf5_combined_table.html",
  include.rownames = FALSE
)