# load libraries
library(data.table)
library("ggplot2")
library(xtable)
dir.create("output/ta3", recursive = TRUE, showWarnings = FALSE)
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
#############################################################################################

#manage age, gender and ethnicity
fit[, age_cat := cut(
  age_at_index_fit,
  breaks = c(0, 40, 50, 60, 70, Inf),
  labels = c("<40", "40-49", "50-59", "60-69", ">=70"),
  right = FALSE
)]

fit[, gender := fifelse(
  sex == "female", "F",
  fifelse(sex == "male", "M", "I")
)]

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

fit[, comp_grp := factor(
  fcase(
    fit_comparator == "", "no comp",
    fit_comparator %in% c("<", "<="), "less",
    fit_comparator %in% c(">", ">="), "more",
    fit_comparator %in% c("=", "~"),  "equal"
  ),
  levels = c("no comp", "less", "more", "equal")
)]

fit[region == "", region := "missing"]

#################################################################################################

fit <- fit[index_fit_value == 0]

# Total counts
total <- data.table(
  variable = "Total",
  level = "Total",
  n = nrow(fit)
)

# Counts by index FIT year
year <- fit[, .(n = .N),
            by = .(level = as.character(index_fit_year))]

year[, variable := "Year"]
setcolorder(year, c("variable", "level", "n"))

# Counts by comparator group
comp <- fit[, .(n = .N),
            by = .(level = as.character(comp_grp))]

comp[, variable := "Comparator"]
setcolorder(comp, c("variable", "level", "n"))

# Combine rows
tab <- rbindlist(
  list(total, year, comp),
  use.names = TRUE
)
tab[, order := fifelse(
  variable == "Total", 1,
  fifelse(variable == "Year", 2, 3)
)]

setorder(tab, order, level)
tab[, order := NULL]


# Add region counts to each row category
tab_long <- rbindlist(list(
  fit[, .(variable = "Total", level = "Total", region)],
  fit[, .(variable = "Year",
          level = as.character(index_fit_year), region)],
  fit[, .(variable = "Comparator",
          level = as.character(comp_grp), region)]
))

tab_count <- tab_long[, .(n = .N),
                      by = .(variable, level, region)]

tab_count <- dcast(
  tab_count,
  variable + level ~ region,
  value.var = "n",
  fill = 0
)

tab_count[, order := fifelse(
  variable == "Total", 1,
  fifelse(variable == "Year", 2, 3)
)]
setorder(tab_count, order, level)
tab_count[, order := NULL]


# Merge overall counts with regional counts
tab_comb <- merge(
  tab, tab_count,
  by = c("variable", "level"),
  all.x = TRUE
)

# Rename overall count
setnames(tab_comb, "n", "Total")

# Identify region columns
region_cols <- setdiff(
  names(tab_comb),
  c("variable", "level", "Total")
)

# Calculate total number of patients in each region
region_denoms <- fit[, .(denom = .N), by = region]

# Calculate percentage for each region
for (r in region_cols) {
  denominator <- region_denoms[region == r, denom]
  
  tab_comb[, (paste0(r, "_pct")) :=
              round(get(r) / denominator * 100, 1)]
}

# Put each region's percentage next to its count
region_order <- unlist(lapply(
  region_cols,
  function(r) c(r, paste0(r, "_pct"))
))

setcolorder(
  tab_comb,
  c("variable", "level", "Total", region_order)
)
tab_comb[, order := fifelse(
  variable == "Total", 1,
  fifelse(variable == "Year", 2, 3)
)]
setorder(tab_comb, order, level)
tab_comb[, order := NULL]
tab_comb <- tab_comb[!level %chin% c("equal", "less", "more")]


print(xtable(tab_comb),
      type = "html", include.rownames = FALSE,
      file = "output/ta3/ta3_region_vs_year_and_comparator.html")
