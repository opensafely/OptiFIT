# load libraries
library(data.table)
library("ggplot2")
library(xtable)
library(here)

fit <- data.table::fread(here::here("output", "dataset.csv.gz"))
setkey(fit, patient_id)

fit[, fit_cat := fcase(
  index_fit_value == 0, "0.00",
  index_fit_value > 0 & index_fit_value < 1, "0.01-0.99",
  index_fit_value == 1, "1.00",
  index_fit_value > 1 & index_fit_value < 2, "1.01-1.99",
  index_fit_value == 2, "2.00",
  index_fit_value > 2 & index_fit_value < 3, "2.01-2.99",
  index_fit_value == 3, "3.00",
  index_fit_value > 3 & index_fit_value < 4, "3.01-3.99",
  index_fit_value == 4, "4.00",
  index_fit_value > 4 & index_fit_value < 5, "4.01-4.99",
  index_fit_value == 5, "5.00",
  index_fit_value > 5 & index_fit_value < 6, "5.01-5.99",
  index_fit_value == 6, "6.00",
  index_fit_value > 6 & index_fit_value < 7, "6.01-6.99",
  index_fit_value == 7, "7.00",
  index_fit_value > 7 & index_fit_value < 8, "7.01-7.99",
  index_fit_value == 8, "8.00",
  index_fit_value > 8 & index_fit_value < 9, "8.01-8.99",
  index_fit_value == 9, "9.00",
  index_fit_value > 9 & index_fit_value < 10, "9.01-9.99",
  index_fit_value == 10, "10.00",
  index_fit_value > 10 & index_fit_value < 11, "10.01-10.99",
  index_fit_value >= 11 & index_fit_value < 20, "11.00-19.99",
  index_fit_value >= 20 & index_fit_value < 40, "20.00-39.99",
  index_fit_value >= 40 & index_fit_value < 100, "40.00-99.99",
  index_fit_value == 100, "100.00",
  index_fit_value > 100 & index_fit_value < 200, "100.01-199.99",
  index_fit_value == 200, "200.00",
  index_fit_value > 200 & index_fit_value < 300, "200.01-299.99",
  index_fit_value == 300, "300.00", 
  index_fit_value > 300 & index_fit_value < 400, "300.01-399.99",
  index_fit_value == 400, "400.00",
  index_fit_value > 400, ">400.00"
)]

fit[, fit_cat := factor(
  fit_cat,
  levels = c(
    "0.00",
    "0.01-0.99",
    "1.00",
    "1.01-1.99",
    "2.00",
    "2.01-2.99",
    "3.00",
    "3.01-3.99",
    "4.00",
    "4.01-4.99",
    "5.00",
    "5.01-5.99",
    "6.00",
    "6.01-6.99",
    "7.00",
    "7.01-7.99",
    "8.00",
    "8.01-8.99",
    "9.00",
    "9.01-9.99",
    "10.00",
    "10.01-10.99",
    "11.00-19.99",
    "20.00-39.99",
    "40.00-99.99",
    "100.00",
    "100.01-199.99",
    "200.00",
    "200.01-299.99",
    "300.00",
    "300.01-399.99",
    "400.00",
    ">400.00"
  ),
  ordered = TRUE
)]

fit[, gender := fifelse(
  sex == "female", "F",
  fifelse(sex == "male", "M", "I")
)]
fit[, .(
  n = .N,
  percentage = round(.N / nrow(fit) * 100, 1)
), keyby = gender]

#manage age, gender and ethnicity
fit[, age_cat := cut(
  age_at_index_fit,
  breaks = c(0, 40, 50, 60, 70, Inf),
  labels = c("<40", "40-49", "50-59", "60-69", ">=70"),
  right = FALSE
)]
fit[, .(
  n = .N,
  percentage = round(.N / nrow(fit) * 100, 1)
), keyby = age_cat]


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
fit[, eth_combined := fcoalesce(eth_gp, eth_sus)]
fit[is.na(eth_combined), eth_combined := "missing"]


fit <- fit[gender != "I"]

#for now
# = or ~, take the value
# remove 0 without comparator
# <= 10, assume 9.9
# otherwise everything else, take the value

fit[, .N, keyby=fit_comparator]

fit[, value := index_fit_value]
fit[(fit_comparator == "<" | fit_comparator == "<=") & index_fit_value == 10, value := 9.99]
fit2 <- fit[!(index_fit_value == 0 & fit_comparator == "")]
fit2[, fit10 := value >= 10]



make_tab <- function(dt, var) {
  dt[, {
    n_false <- sum(fit10 == FALSE, na.rm = TRUE)
    n_true  <- sum(fit10 == TRUE,  na.rm = TRUE)
    .(
      overall        = .N,
      overall_colpct = round(.N / nrow(dt) * 100, 1),
      fitn           = n_false,
      fitn_rowpct    = round(n_false / (n_false + n_true) * 100, 1),
      fitp           = n_true,
      fitp_rowpct    = round(n_true / (n_false + n_true) * 100, 1)
    )
  }, keyby = var][
    , `:=`(variable = var, level = as.character(get(var)))
  ][
    , c("variable", "level", "overall", "overall_colpct",
        "fitn", "fitn_rowpct", "fitp", "fitp_rowpct"), with = FALSE
  ]
}

vars <- c("index_fit_year", "gender", "age_cat", "region", "eth_combined", "imd_quintile")

fit2_test <- rbindlist(lapply(vars, make_tab, dt = fit2))
total <- fit2[, {
  n_false <- sum(fit10 == FALSE, na.rm = TRUE)
  n_true  <- sum(fit10 == TRUE,  na.rm = TRUE)
  .(variable = "Total", level = "", overall = .N, overall_colpct = 100,
    fitn = n_false, fitn_rowpct = round(n_false / (n_false + n_true) * 100, 1),
    fitp = n_true,  fitp_rowpct = round(n_true  / (n_false + n_true) * 100, 1))
}]

fit2_test <- rbindlist(list(total, fit2_test))
fit2_test
print(
  xtable(fit2_test),
  type = "html",
  include.rownames = FALSE,
  file = "output/tbl1_test_cohort.html"
)
