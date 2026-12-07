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
fit[, comp_grp := factor(
  fcase(
    fit_comparator %in% c("<", "<="), "less",
    fit_comparator %in% c(">", ">="), "more",
    fit_comparator %in% c("=", "~"),  "equal"
  ),
  levels = c("less", "more", "equal")
)]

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


## fit_cat by region
reg <- fit2[, .N, keyby = .(fit_cat, region)]
reg[region == "", region := "missing"]
reg[, rowpct := round(N / sum(N) * 100, 1), by = fit_cat]
reg[, colpct := round(N / sum(N) * 100, 1), by = region]  
reg_wide <- dcast(reg, fit_cat ~ region, value.var = c("N", "rowpct", "colpct"), fill = 0)
reg_tot <- fit2[, .(Total = .N), keyby = fit_cat]
reg_tot[, Total_colpct := round(Total / sum(Total) * 100, 1)]
tab_reg <- merge(reg_tot, reg_wide, by = "fit_cat")
setnames(tab_reg, "fit_cat", "level")

# put each region's N next to its rowpct
regions <- unique(reg$region)
setcolorder(tab_reg, c("level", "Total", "Total_colpct",
                       as.vector(rbind(paste0("N_", regions),
                                       paste0("rowpct_", regions),
                                       paste0("colpct_", regions)))))

## comp_grp by region
## ---- 2. comp_grp by region ----
comp <- fit2[, .N, keyby = .(comp_grp, region)]
comp[region == "", region := "missing"]
comp[, rowpct := round(N / sum(N) * 100, 1), by = comp_grp]
comp[, colpct := round(N / sum(N) * 100, 1), by = region] 

comp_wide <- dcast(comp, comp_grp ~ region, value.var = c("N", "rowpct", "colpct"), fill = 0)

comp_tot <- fit2[, .(Total = .N), keyby = comp_grp]
comp_tot[, Total_colpct := round(Total / sum(Total) * 100, 1)]

tab_comp <- merge(comp_tot, comp_wide, by = "comp_grp")
setnames(tab_comp, "comp_grp", "level")
setcolorder(tab_comp, c("level", "Total",
                        as.vector(rbind(paste0("N_", regions),
                                        paste0("rowpct_", regions),
                                        paste0("colpct_", regions)))))

tab_region_value_comp <- rbind(tab_reg, tab_comp)
setcolorder(tab_region_value_comp, c("level", "Total"))
print(
  xtable(tab_region_value_comp),
  type = "html",
  include.rownames = FALSE,
  file = "output/tbl_value_distribution_among_region.html"
)

## fit_cat tables
reg_N   <- tab_reg[, c("level", "Total", paste0("N_",      regions)), with = FALSE]
reg_row <- tab_reg[, c("level", "Total", paste0("rowpct_", regions)), with = FALSE]
reg_col <- tab_reg[, c("level", "Total", "Total_colpct", paste0("colpct_", regions)), with = FALSE]

## comp_grp tables
comp_N   <- tab_comp[, c("level", "Total", paste0("N_",      regions)), with = FALSE]
comp_row <- tab_comp[, c("level", "Total", paste0("rowpct_", regions)), with = FALSE]
comp_col <- tab_comp[, c("level", "Total", "Total_colpct", paste0("colpct_", regions)), with = FALSE]

tab_N   <- rbind(reg_N[,   variable := "fit_cat"],   comp_N[,   variable := "comp_grp"])
tab_row <- rbind(reg_row[, variable := "fit_cat"],   comp_row[, variable := "comp_grp"])
tab_col <- rbind(reg_col[, variable := "fit_cat"],   comp_col[, variable := "comp_grp"])

setcolorder(tab_N,   "variable")
setcolorder(tab_row, "variable")
setcolorder(tab_col, "variable")

print(
  xtable(tab_N),
  type = "html",
  include.rownames = FALSE,
  file = "output/tbl_test_cohort_valueonly.html"
)
print(
  xtable(tab_row),
  type = "html",
  include.rownames = FALSE,
  file = "output/tbl_test_cohort_rowpct.html"
)
print(
  xtable(tab_col),
  type = "html",
  include.rownames = FALSE,
  file = "output/tbl_test_cohort_colpct.html"
)

