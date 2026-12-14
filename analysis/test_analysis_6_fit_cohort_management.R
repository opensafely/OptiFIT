# load libraries
library(data.table)
library("ggplot2")
library(xtable)
dir.create("output/ta6", recursive = TRUE, showWarnings = FALSE)
fit <- data.table::fread(here::here("output", "dataset.csv.gz"))
setkey(fit, patient_id)
fit[, fit_cat := fcase(
  index_fit_value == 0, "0.0",
  index_fit_value > 0 & index_fit_value < 1, "0.1-0.9",
  index_fit_value == 1, "1.0",
  index_fit_value > 1 & index_fit_value < 2, "1.1-1.9",
  index_fit_value == 2, "2.0",
  index_fit_value > 2 & index_fit_value < 3, "2.1-2.9",
  index_fit_value == 3, "3.0",
  index_fit_value > 3 & index_fit_value < 4, "3.1-3.9",
  index_fit_value == 4, "4.0",
  index_fit_value > 4 & index_fit_value < 5, "4.1-4.9",
  index_fit_value == 5, "5.0",
  index_fit_value > 5 & index_fit_value < 6, "5.1-5.9",
  index_fit_value == 6, "6.0",
  index_fit_value > 6 & index_fit_value < 7, "6.1-6.9",
  index_fit_value == 7, "7.0",
  index_fit_value > 7 & index_fit_value < 8, "7.1-7.9",
  index_fit_value == 8, "8.0",
  index_fit_value > 8 & index_fit_value < 9, "8.1-8.9",
  index_fit_value == 9, "9.0",
  index_fit_value > 9 & index_fit_value < 10, "9.1-9.9",
  index_fit_value == 10, "10.0",
  index_fit_value > 10 & index_fit_value < 11, "10.1-10.9",
  index_fit_value >= 11 & index_fit_value < 20, "11.0-19.9",
  index_fit_value == 20, "20.0",
  index_fit_value > 20 & index_fit_value < 40, "20.1-39.9",
  index_fit_value >= 40 & index_fit_value < 100, "40.0-99.9",
  index_fit_value == 100, "100.0",
  index_fit_value > 100 & index_fit_value < 200, "100.1-199.9",
  index_fit_value == 200, "200.0",
  index_fit_value > 200 & index_fit_value < 300, "200.1-299.9",
  index_fit_value == 300, "300.0",
  index_fit_value > 300 & index_fit_value < 400, "300.1-399.9",
  index_fit_value == 400, "400.0",
  index_fit_value > 400, ">400.0"
)]

fit[, fit_cat := factor(
  fit_cat,
  levels = c(
    "0.0", "0.1-0.9",
    "1.0", "1.1-1.9",
    "2.0", "2.1-2.9",
    "3.0", "3.1-3.9",
    "4.0", "4.1-4.9",
    "5.0", "5.1-5.9",
    "6.0", "6.1-6.9",
    "7.0", "7.1-7.9",
    "8.0", "8.1-8.9",
    "9.0", "9.1-9.9",
    "10.0", "10.1-10.9",
    "11.0-19.9", "20.0",
    "20.1-39.9", "40.0-99.9",
    "100.0", "100.1-199.9",
    "200.0", "200.1-299.9",
    "300.0", "300.1-399.9",
    "400.0", ">400.0"
  ),
  ordered = TRUE
)]

fit[, gender := factor(
  fifelse(
    sex == "female", "F",
    fifelse(sex == "male", "M", "I")
  ),
  levels = c("F", "M", "I")
)]

fit[, age_cat := cut(
  age_at_index_fit,
  breaks = c(0, 40, 50, 60, 70, Inf),
  labels = c("<40", "40-49", "50-59", "60-69", ">=70"),
  right = FALSE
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

fit[, eth_gp5 := fcase(
  eth_gp %in% c(1, 2, 3), "White",
  eth_gp %in% c(4, 5, 6, 7), "Mixed",
  eth_gp %in% c(8, 9, 10, 11), "Asian",
  eth_gp %in% c(12, 13, 14), "Black",
  eth_gp %in% c(15, 16), "Others",
  default = NA_character_
)]

fit[, eth_grp := factor(
  fcoalesce(eth_gp5, eth_sus5),
  levels = c("White", "Mixed", "Asian", "Black", "Others")
)]

fit[, comp_grp := factor(
  fcase(
    fit_comparator %in% c("<", "<="), "less",
    fit_comparator %in% c(">", ">="), "more",
    fit_comparator %in% c("=", "~"),  "equal"
  ),
  levels = c("less", "more", "equal")
)]

fit[region == "", region := NA_character_]
fit[, region := factor(region)]
fit[, imd_quintile := factor(imd_quintile)]

fit[, .N, keyby = sex]
fit <- fit[gender != "I"]

setnames(fit, c("age_at_index_fit", "index_fit_date", "index_fit_year", "index_fit_value", "fit_comparator", "index_fit_code", "date_of_death", "ons_deaths", "rural_urban_classification", "imd_quintile"),
         c("fitage", "fitdate", "fityear", "fitvalue", "fitcomp", "fitcode", "ddate", "ons_ddate", "ruc", "imd5"))

saveRDS(fit, "output/managed_data_1.rds")

#fit <- readRDS("output/managed_data_1.rds")

#######################################################################################
# Total
total <- fit[, .N, by = fityear]
total[, variable := "Total"]

total <- dcast(
  total,
  variable ~ fityear,
  value.var = "N"
)
total[, rowtotal := rowSums(.SD), .SDcols = -1]
setcolorder(total, c("variable", "rowtotal", setdiff(names(total), c("variable", "rowtotal"))))


# Column percentage function
add_pct <- function(dt) {
  dt <- copy(dt)
  first_col <- names(dt)[1]
  # Row total percentage
  dt[, rowtotal_pct := round(rowtotal / sum(rowtotal) * 100, 1)]
  # Identify yearly columns
  years <- names(total)[-(1:2)]
  # Yearly column percentages
  for (y in years) {
    dt[, paste0(y, "_pct") := round(
      get(y) / total[[y]][1] * 100,
      1
    )]
  }
  # Arrange columns
  year_cols <- as.vector(sapply(years, function(y) {
    c(y, paste0(y, "_pct"))
  }))
  setcolorder(dt, c(first_col, "rowtotal", "rowtotal_pct", year_cols))
  dt
}

# Gender
gender <- fit[, .N, by = .(gender, fityear)]
gender <- dcast(gender, gender ~ fityear,
                value.var = "N", fill = 0)
gender[, rowtotal := rowSums(.SD), .SDcols = -1]
setcolorder(gender, c("gender", "rowtotal", setdiff(names(gender), c("gender", "rowtotal"))))

# Age
age <- fit[, .N, by = .(age_cat, fityear)]
age <- dcast(age, age_cat ~ fityear,
             value.var = "N", fill = 0)
age[, rowtotal := rowSums(.SD), .SDcols = -1]
setcolorder(age, c("age_cat", "rowtotal", setdiff(names(age), c("age_cat", "rowtotal"))))

# Ethnicity
ethnicity <- fit[, .N, by = .(eth_grp, fityear)]
ethnicity <- dcast(ethnicity, eth_grp ~ fityear,
                   value.var = "N", fill = 0)
ethnicity[, rowtotal := rowSums(.SD), .SDcols = -1]
setcolorder(ethnicity, c("eth_grp", "rowtotal", setdiff(names(ethnicity), c("eth_grp", "rowtotal"))))

# Comparator
comp <- fit[, .N, by = .(comp_grp, fityear)]
comp <- dcast(comp, comp_grp ~ fityear,
              value.var = "N", fill = 0)
comp[, rowtotal := rowSums(.SD), .SDcols = -1]
setcolorder(comp, c("comp_grp", "rowtotal", setdiff(names(comp), c("comp_grp", "rowtotal"))))

# Region
region <- fit[, .N, by = .(region, fityear)]
region <- dcast(region, region ~ fityear,
                value.var = "N", fill = 0)
region[, rowtotal := rowSums(.SD), .SDcols = -1]
setcolorder(region, c("region", "rowtotal", setdiff(names(region), c("region", "rowtotal"))))

# IMD
imd <- fit[, .N, by = .(imd5, fityear)]
imd <- dcast(imd, imd5 ~ fityear,
             value.var = "N", fill = 0)
imd[, rowtotal := rowSums(.SD), .SDcols = -1]
setcolorder(imd, c("imd5", "rowtotal", setdiff(names(imd), c("imd5", "rowtotal"))))

#column percentages
gender <- add_pct(gender)
age <- add_pct(age)
ethnicity <- add_pct(ethnicity)
region <- add_pct(region)
imd <- add_pct(imd)
comp <- add_pct(comp)


# Combine tables
table <- list(total, gender, age, ethnicity, imd, region)

# Rename first column to variable
table <- lapply(table, function(x) {
  setnames(x, 1, "variable")
  x
})

# Bind tables together
final_table <- rbindlist(table, use.names = TRUE, fill = TRUE)
year_cols <- as.vector(sapply(2019:2024, function(y) {
  c(as.character(y), paste0(y, "_pct"))
}))
setcolorder(final_table, c("variable", "rowtotal", "rowtotal_pct", year_cols))
rm(year_cols)

# Export HTML
print(
  xtable(final_table),
  type = "html",
  include.rownames = FALSE,
  file = "output/ta6/ta6_fit_by_year.html"
)
rm(list = setdiff(ls(), c("fit", "final_table")))


#keep only columns variable, rowtotal and rowtotal_pct
first_row <- transpose(final_table[1, ])
first_row <- first_row[!is.na(V1) & V1 !="Total"]
first_row[, variable := c("total", as.character(2019:2024))]
setnames(first_row, "V1", "study_population")
setcolorder(first_row, c("variable", "study_population" ))
first_row[, `col%` := round(
  as.numeric(study_population) / as.numeric(study_population[1]) * 100,
  1
)]
final_table <- final_table[, .(variable, rowtotal, rowtotal_pct)]
setnames(
  final_table,
  c("rowtotal", "rowtotal_pct"),
  c("study_population", "col%")
)
final_table <- final_table[variable != "Total" | is.na(variable)]
final_table <- rbind(first_row, final_table)

den_tab <- readRDS("output/ta5/ta5_denominator_by_year.rds")
identical(final_table$variable, den_tab$variable)
first_row <- transpose(den_tab[1, ])
first_row <- first_row[!is.na(V1) & V1 !="Total"]
first_row[, variable := c("Total", as.character(2019:2024))]
setnames(first_row, "V1", "denominator")
setcolorder(first_row, c("variable", "denominator" ))
first_row[, `col%` := round(
  as.numeric(denominator) / as.numeric(denominator[1]) * 100,
  1
)]
den_tab <- den_tab[, .(variable, rowtotal, rowtotal_pct)]
setnames(
  den_tab,
  c("rowtotal", "rowtotal_pct"),
  c("denominator", "col%")
)
den_tab <- den_tab[variable != "Total" | is.na(variable)]
den_tab <- rbind(first_row, den_tab)
rm(first_row)
final_combined <- cbind(den_tab, final_table[, !"variable"])
final_combined[, `:=`(
  study_population = as.integer(study_population),
  denominator = as.integer(denominator)
)]
final_combined[, `row%` := round(
  study_population / denominator * 100,
  1
)]

# Export HTML
print(
  xtable(final_combined),
  type = "html",
  include.rownames = FALSE,
  file = "output/ta6/ta6_fit_and_denominator.html"
)
