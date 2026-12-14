# load libraries
library(data.table)
library("ggplot2")
library(xtable)
dir.create("output/ta7", recursive = TRUE, showWarnings = FALSE)
fit <- readRDS("output/managed_data_1.rds")


val <- fit[, .(N = .N), keyby = .(region, fitvalue, comp_grp)][
  (fitvalue == 0 & is.na(comp_grp)) |
    (fitvalue %in% c(4, 7, 10) & comp_grp %in% c("less", "equal")) |
    (fitvalue %in% c(200, 400) & comp_grp %in% c("equal", "more"))]

# Create row labels
val[, variable := fcase(
  fitvalue == 0, "FIT = 0",
  fitvalue == 4 & comp_grp == "less", "FIT < 4",
  fitvalue == 4 & comp_grp == "equal", "FIT = 4",
  fitvalue == 7 & comp_grp == "less", "FIT < 7",
  fitvalue == 7 & comp_grp == "equal", "FIT = 7",
  fitvalue == 10 & comp_grp == "less", "FIT < 10",
  fitvalue == 10 & comp_grp == "equal", "FIT = 10",
  fitvalue == 200 & comp_grp == "equal", "FIT = 200",
  fitvalue == 200 & comp_grp == "more", "FIT > 200",
  fitvalue == 400 & comp_grp == "equal", "FIT = 400",
  fitvalue == 400 & comp_grp == "more", "FIT > 400"
)]

# Add total FIT row
total <- fit[, .(N = .N), by = region]
total[, variable := "total fit"]

# Combine
val <- rbind(
  total[, .(region, variable, N)],
  val[, .(region, variable, N)]
)

val <- dcast(val, variable ~ region, value.var = "N", fill = 0)

# Identify region columns
regions <- setdiff(names(val), "variable")

# Calculate percentages for each region
for (r in regions) {
  total <- val[variable == "total fit", get(r)]
  
  val[, (paste0(r, "_pct")) := round(
    get(r) / total * 100, 1
  )]
}

# Re-identify region columns (exclude percentage columns)
regions <- setdiff(
  names(val),
  c("variable", grep("_pct$", names(val), value = TRUE))
)

# Arrange count and percentage columns side by side
new_order <- c(
  "variable",
  unlist(lapply(
    setdiff(regions, "NA"),
    function(r) c(r, paste0(r, "_pct"))
  )),
  "NA",
  "NA_pct"
)

setcolorder(val, new_order)

# Suppress counts <10 and their corresponding percentages
for (r in regions) {
  pct_col <- paste0(r, "_pct")
  
  val[, (r) := as.character(get(r))]
  val[as.numeric(get(r)) < 10, (r) := "<10"]
  val[get(r) == "<10", (pct_col) := NA_real_]
}

# Order rows
row_order <- c(
  "total fit",
  "FIT = 0",
  "FIT < 4",
  "FIT = 4",
  "FIT < 7",
  "FIT = 7",
  "FIT < 10",
  "FIT = 10",
  "FIT = 200",
  "FIT > 200",
  "FIT = 400",
  "FIT > 400"
)

val[, variable := factor(variable, levels = row_order)]
setorder(val, variable)
val[, variable := as.character(variable)]

print(
  xtable(val),
  type = "html",
  include.rownames = FALSE,
  file = "output/ta7/ta7_value_by_region.html"
)
