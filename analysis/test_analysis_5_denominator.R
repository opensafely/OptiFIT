# load libraries
library(data.table)
library("ggplot2")
library(xtable)
dir.create("output/ta5", recursive = TRUE, showWarnings = FALSE)
den <- fread("output/dataset_denominator.csv.gz")
cols <- grep("^denom_", names(den), value = TRUE)
den[, (cols) := lapply(.SD, factor,
                       levels = c("F", "T"),
                       labels = c("FALSE", "TRUE")),
    .SDcols = cols]
rm(cols)
den[, gender := factor(
  fifelse(
    sex == "female", "F",
    fifelse(sex == "male", "M", "I")
  ),
  levels = c("F", "M", "I")
)]
den[, .N, keyby=sex]
den <- den[gender != "I"]

year <- den[, .(
  `2019` = sum(denom_2019 == TRUE, na.rm = TRUE),
  `2020` = sum(denom_2020 == TRUE, na.rm = TRUE),
  `2021` = sum(denom_2021 == TRUE, na.rm = TRUE),
  `2022` = sum(denom_2022 == TRUE, na.rm = TRUE),
  `2023` = sum(denom_2023 == TRUE, na.rm = TRUE),
  `2024` = sum(denom_2024 == TRUE, na.rm = TRUE)
)]
year[, rowtotal := rowSums(.SD)]
year[, total := "Total"]
setcolorder(year, c("total", "rowtotal", setdiff(names(year), c("total", "rowtotal"))))

# Function to add column percentages
add_pct <- function(dt, variable) {
  dt <- copy(dt)
  # Row total count
  dt[, rowtotal := rowSums(.SD), .SDcols = -1]
  # Row total count and percentage in the same cell
  dt[, rowtotal := paste0(
    format(rowtotal, big.mark = ","),
    " (", round(as.numeric(sub(",", "", rowtotal)) / sum(as.numeric(sub(",", "", rowtotal))) * 100, 1), "%)"
  )]
  # Yearly count and column percentage in the same cell
  for (y in 2019:2024) {
    dt[, (as.character(y)) := paste0(
      format(get(as.character(y)), big.mark = ","),
      " (",
      round(get(as.character(y)) / year[[as.character(y)]][1] * 100, 1),
      "%)"
    )]
  }
  setcolorder(dt, c(variable, "rowtotal", as.character(2019:2024)))
  dt
}

gender <- den[, .(
  `2019` = sum(denom_2019 == TRUE, na.rm = TRUE),
  `2020` = sum(denom_2020 == TRUE, na.rm = TRUE),
  `2021` = sum(denom_2021 == TRUE, na.rm = TRUE),
  `2022` = sum(denom_2022 == TRUE, na.rm = TRUE),
  `2023` = sum(denom_2023 == TRUE, na.rm = TRUE),
  `2024` = sum(denom_2024 == TRUE, na.rm = TRUE)
), by = gender]


#region
region_cols <- paste0("region_", 2019:2024)
den[, (region_cols) := lapply(.SD, function(x) {
  x <- as.character(x)
  x[x == ""] <- NA_character_
  factor(x)
}), .SDcols = region_cols]
r2019 <- den[denom_2019 == TRUE, .N, by = .(region = region_2019)]
r2019[, year := "2019"]
r2020 <- den[denom_2020 == TRUE, .N, by = .(region = region_2020)]
r2020[, year := "2020"]
r2021 <- den[denom_2021 == TRUE, .N, by = .(region = region_2021)]
r2021[, year := "2021"]
r2022 <- den[denom_2022 == TRUE, .N, by = .(region = region_2022)]
r2022[, year := "2022"]
r2023 <- den[denom_2023 == TRUE, .N, by = .(region = region_2023)]
r2023[, year := "2023"]
r2024 <- den[denom_2024 == TRUE, .N, by = .(region = region_2024)]
r2024[, year := "2024"]

region_long <- rbindlist(list(r2019, r2020, r2021, r2022, r2023, r2024))
region <- dcast(
  region_long,
  region ~ year,
  value.var = "N",
  fill = 0
)
rm(r2019, r2020, r2021, r2022, r2023, r2024, region_long, region_cols)

#IMD
i2019 <- den[denom_2019 == TRUE, .N, by = .(imd = imd_2019)]
i2019[, year := "2019"]
i2020 <- den[denom_2020 == TRUE, .N, by = .(imd = imd_2020)]
i2020[, year := "2020"]
i2021 <- den[denom_2021 == TRUE, .N, by = .(imd = imd_2021)]
i2021[, year := "2021"]
i2022 <- den[denom_2022 == TRUE, .N, by = .(imd = imd_2022)]
i2022[, year := "2022"]
i2023 <- den[denom_2023 == TRUE, .N, by = .(imd = imd_2023)]
i2023[, year := "2023"]
i2024 <- den[denom_2024 == TRUE, .N, by = .(imd = imd_2024)]
i2024[, year := "2024"]
imd_long <- rbindlist(list(i2019, i2020, i2021, i2022, i2023, i2024))
imd <- dcast(
  imd_long,
  imd ~ year,
  value.var = "N",
  fill = 0
)
rm(i2019, i2020, i2021, i2022, i2023, i2024, imd_long)

#age
age_cols <- paste0("age_", 2019:2024)
age_cat_cols <- paste0("age_cat_", 2019:2024)

den[, (age_cat_cols) := lapply(.SD, function(x) {
  cut(
    x,
    breaks = c(0, 40, 50, 60, 70, Inf),
    labels = c("<40", "40-49", "50-59", "60-69", ">=70"),
    right = FALSE
  )
}), .SDcols = age_cols]

age_long <- rbindlist(lapply(2019:2024, function(y) {
  den[get(paste0("denom_", y)) == TRUE,
      .(n = .N),
      by = .(age_cat = get(paste0("age_cat_", y)))
  ][, year := as.character(y)]
}))
age <- dcast(
  age_long,
  age_cat ~ year,
  value.var = "n",
  fill = 0
)
rm(age_cat_cols, age_cols, age_long)

#Ethnicity
# Convert ethnicity codes A-S into numeric categories
eth_sus_cols <- paste0("eth_sus", 2019:2024)
eth_sus5_cols <- paste0("eth_sus5_", 2019:2024)

den[, (eth_sus_cols) := lapply(.SD, function(x) {
  match(
    x,
    c("A", "B", "C", "D", "E", "F", "G", "H",
      "J", "K", "L", "M", "N", "P", "R", "S")
  )
}), .SDcols = eth_sus_cols]


den[, (eth_sus5_cols) := lapply(.SD, function(x) {
  fcase(
    x %in% c(1, 2, 3), "White",
    x %in% c(4, 5, 6, 7), "Mixed",
    x %in% c(8, 9, 10, 11), "Asian",
    x %in% c(12, 13, 14), "Black",
    x %in% c(15, 16), "Others",
    default = NA_character_
  )
}), .SDcols = eth_sus_cols]

eth_gp_cols <- paste0("eth_gp", 2019:2024)
eth_gp5_cols <- paste0("eth_gp5_", 2019:2024)

den[, (eth_gp5_cols) := lapply(.SD, function(x) {
  fcase(
    x %in% c(1, 2, 3), "White",
    x %in% c(4, 5, 6, 7), "Mixed",
    x %in% c(8, 9, 10, 11), "Asian",
    x %in% c(12, 13, 14), "Black",
    x %in% c(15, 16), "Others",
    default = NA_character_
  )
}), .SDcols = eth_gp_cols]

#combine
eth_combined_cols <- paste0("eth_combined_", 2019:2024)

# Combine GP and SUS ethnicity (GP takes priority)
den[, (eth_combined_cols) := lapply(seq_along(eth_gp5_cols), function(i) {
  factor(
    fcoalesce(
      get(eth_gp5_cols[i]),
      get(eth_sus5_cols[i])
    ),
    levels = c("White", "Mixed", "Asian", "Black", "Others")
  )
})]

ethnicity_long <- rbindlist(lapply(2019:2024, function(y) {
    den[
    get(paste0("denom_", y)) == TRUE,
    .(n = .N),
    by = .(ethnicity = get(paste0("eth_combined_", y)))
  ][, year := as.character(y)]
}))

ethnicity <- dcast(
  ethnicity_long,
  ethnicity ~ year,
  value.var = "n",
  fill = 0
)
rm(ethnicity_long, eth_combined_cols, eth_gp_cols, eth_gp5_cols, eth_sus_cols, eth_sus5_cols)


gender <- add_pct(gender, "gender")
age <- add_pct(age, "age_cat")
ethnicity <- add_pct(ethnicity, "ethnicity")
imd <- add_pct(imd, "imd")
region <- add_pct(region, "region")


table <- list(year, gender, age, ethnicity, imd, region)

table <- lapply(table, function(x) {
  setnames(x, 1, "variable")
  x
})

final_table <- rbindlist(table, use.names = TRUE, fill = TRUE)

setcolorder(final_table, c(
  "variable", "rowtotal", as.character(2019:2024)
))
rm(year_cols)
setnames(final_table, "rowtotal", "person-year")

print(
  xtable(final_table),
  type = "html",
  include.rownames = FALSE,
  file = "output/ta5/ta5_denominator_by_year.html"
)
fwrite(final_table, "output/ta5/ta5_denominator_by_year.csv")
saveRDS(final_table, "output/ta5/ta5_denominator_by_year.rds")

################################################################



