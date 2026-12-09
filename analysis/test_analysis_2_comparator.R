# load libraries
library(data.table)
library("ggplot2")
library(xtable)
dir.create("output/ta2", recursive = TRUE, showWarnings = FALSE)
fit <- data.table::fread(here::here("output", "dataset.csv.gz"))
setkey(fit, patient_id)
fit[, fit_cat := fcase(
  index_fit_value == 0, "0.0",
  index_fit_value > 0 & index_fit_value < 1, "0.0-1.0",
  index_fit_value == 1, "1.0",
  index_fit_value > 1 & index_fit_value < 2, "1.0-2.0",
  index_fit_value == 2, "2.0",
  index_fit_value > 2 & index_fit_value < 3, "2.0-3.0",
  index_fit_value == 3, "3.0",
  index_fit_value > 3 & index_fit_value < 4, "3.0-4.0",
  index_fit_value == 4, "4.0",
  index_fit_value > 4 & index_fit_value < 5, "4.0-5.0",
  index_fit_value == 5, "5.0",
  index_fit_value > 5 & index_fit_value < 6, "5.0-6.0",
  index_fit_value == 6, "6.0",
  index_fit_value > 6 & index_fit_value < 7, "6.0-7.0",
  index_fit_value == 7, "7.0",
  index_fit_value > 7 & index_fit_value < 8, "7.0-8.0",
  index_fit_value == 8, "8.0",
  index_fit_value > 8 & index_fit_value < 9, "8.0-9.0",
  index_fit_value == 9, "9.0",
  index_fit_value > 9 & index_fit_value < 10, "9.0-10.0",
  index_fit_value == 10, "10.0",
  index_fit_value > 10 & index_fit_value < 11, "10.0-11.0",
  index_fit_value >= 11 & index_fit_value < 20, "11.0-20.0",
  index_fit_value == 20, "20.0",
  index_fit_value > 20 & index_fit_value < 40, "20.0-40.0",
  index_fit_value >= 40 & index_fit_value < 100, "40.0-100.0",
  index_fit_value == 100, "100.0",
  index_fit_value > 100 & index_fit_value < 200, "100.0-200.0",
  index_fit_value == 200, "200.0",
  index_fit_value > 200 & index_fit_value < 300, "200.0-300.0",
  index_fit_value == 300, "300.0",
  index_fit_value > 300 & index_fit_value < 400, "300.0-400.0",
  index_fit_value == 400, "400.0",
  index_fit_value > 400, ">400.0"
)]

fit[, fit_cat := factor(
  fit_cat,
  levels = c(
    "0.0",
    "0.0-1.0",
    "1.0",
    "1.0-2.0",
    "2.0",
    "2.0-3.0",
    "3.0",
    "3.0-4.0",
    "4.0",
    "4.0-5.0",
    "5.0",
    "5.0-6.0",
    "6.0",
    "6.0-7.0",
    "7.0",
    "7.0-8.0",
    "8.0",
    "8.0-9.0",
    "9.0",
    "9.0-10.0",
    "10.0",
    "10.0-11.0",
    "11.0-20.0",
    "20.0",
    "20.0-40.0",
    "40.0-100.0",
    "100.0",
    "100.0-200.0",
    "200.0",
    "200.0-300.0",
    "300.0",
    "300.0-400.0",
    "400.0",
    ">400.0"
  ),
  ordered = TRUE
)]
fit[, gender := fifelse(
  sex == "female", "F",
  fifelse(sex == "male", "M", "I")
)]
fit <- fit[gender != "I"]
######################################################################

fit[, comp_grp := factor(
  fcase(
    fit_comparator == "", "no comp",
    fit_comparator %in% c("<", "<="), "less",
    fit_comparator %in% c(">", ">="), "more",
    fit_comparator %in% c("=", "~"),  "equal"
  ),
  levels = c("no comp", "less", "more", "equal")
)]
fit[, .N, keyby=comp_grp]

#table for comp
tot <- fit[, .(total = .N), keyby = fit_cat]
comp <- fit[comp_grp != "no comp", .(comp_n = .N), keyby = fit_cat]
grp <- fit[, .N, by = .(fit_cat, comp_grp)]
grp <- dcast(grp, fit_cat ~ comp_grp, value.var = "N", fill = 0)

a <- merge(tot, comp, by = "fit_cat", all.x = TRUE)
a <- merge(a, grp, by = "fit_cat", all.x = TRUE)

#rounding
b <- copy(a)
cols <- setdiff(names(b), "fit_cat")
b[, (cols) := lapply(.SD, function(x) {
  as.integer(round(x / 10) * 10)
}), .SDcols = cols]

b[, `:=`(
  no_comp_pct = round(`no comp` / total * 100, 1),
  comp_pct  = round(comp_n / total * 100, 1),
  equal_pct = round(equal / total * 100, 1),
  less_pct = round(less / total * 100, 1),
  more_pct = round(more / total * 100, 1)
)]

setcolorder(b, c(
  "fit_cat",
  "total",
  "no comp",
  "no_comp_pct",
  "comp_n",
  "comp_pct",
  "equal",
  "equal_pct",
  "less",
  "less_pct",
  "more",
  "more_pct"
))

print(xtable(b), type = "html", include.rownames = FALSE,
      file = "output/ta2/ta2_fitcat_vs_comparator.html")

################################################################################
#make = and ~ as no comparator
fit[, comp_grp2 := factor(
  fcase(
    fit_comparator %in% c("<", "<="), "less",
    fit_comparator %in% c(">", ">="), "more",
    fit_comparator %in% c("=", "~", ""), "no comp"
  ),
  levels = c("no comp", "less", "more")
)]
fit[, .N, keyby=comp_grp2]

#table for comp
tot <- fit[, .(total = .N), keyby = fit_cat]
comp <- fit[comp_grp2 != "no comp", .(comp_n = .N), keyby = fit_cat]
grp <- fit[, .N, by = .(fit_cat, comp_grp2)]
grp <- dcast(grp, fit_cat ~ comp_grp2, value.var = "N", fill = 0)

c <- merge(tot, comp, by = "fit_cat", all.x = TRUE)
c <- merge(c, grp, by = "fit_cat", all.x = TRUE)

#rounding
d <- copy(c)
cols <- setdiff(names(d), "fit_cat")
d[, (cols) := lapply(.SD, function(x) {
  as.integer(round(x / 10) * 10)
}), .SDcols = cols]

d[, `:=`(
  no_comp_pct = round(`no comp` / total * 100, 1),
  comp_pct  = round(comp_n / total * 100, 1),
  less_pct = round(less / total * 100, 1),
  more_pct = round(more / total * 100, 1)
)]

setcolorder(d, c(
  "fit_cat",
  "total",
  "no comp",
  "no_comp_pct",
  "comp_n",
  "comp_pct",
  "less",
  "less_pct",
  "more",
  "more_pct"
))

print(xtable(d),
      type = "html", include.rownames = FALSE,
      file = "output/ta2/ta2_fitcat_vs_comparator_assume_equal_as_no_comparator.html")


