# load libraries
library(data.table)
library("ggplot2")
library(xtable)

fit <- data.table::fread(here::here("output", "dataset.csv.gz"))
setkey(fit, patient_id)


fit <- fit[sex == "male" | sex == "female"]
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

fit[, gender := fifelse(
  sex == "female", "F",
  fifelse(sex == "male", "M", "I")
)]
fit[, .(
  n = .N,
  percentage = round(.N / nrow(fit) * 100, 1)
), keyby = gender]

fit[, eth_grp := fcase(
  ethnicity_sus %in% c("A", "B", "C"), "White",
  ethnicity_sus %in% c("D", "E", "F", "G"), "Mixed",
  ethnicity_sus %in% c("H", "J", "K", "L"), "Asian",
  ethnicity_sus %in% c("M", "N", "P"), "Black",
  ethnicity_sus %in% c("R", "S", "Z"), "Others",
  default = NA_character_
)]

fit[, comp_grp := factor(
  fcase(
    fit_comparator %in% c("<", "<="), "less",
    fit_comparator %in% c(">", ">="), "more",
    fit_comparator %in% c("=", "~"),  "equal"
  ),
  levels = c("less", "more", "equal")
)]

fit[region == "", region := " Missing"]

fit0 <- fit[index_fit_value == 0]
fit0[region == "", region := "no region"]

make_tab <- function(v) {
  lv <- if (is.factor(fit[[v]])) levels(fit[[v]]) else sort(unique(fit[[v]]))
  
  t_all <- table(factor(fit[[v]], levels = lv))
  t     <- table(factor(fit0[[v]], levels = lv), fit0$region)
  
  total  <- rowSums(t)
  n_all  <- as.integer(t_all)
  rowpct <- round(100 * prop.table(t, 1), 1)   # share of each category in each region
  colpct <- round(100 * prop.table(t, 2), 1)   # share of each region's patients in each category
  
  out <- data.table(
    variable        = v,
    level           = rownames(t),
    All_fit         = paste0(n_all, " (", round(100 * n_all / sum(n_all), 1), "%)"),
    All_zero        = paste0(total, " (", round(100 * total / sum(total), 1), "%)"),
    All_zero_rowpct = paste0(round(100 * total / n_all, 1), "%")
  )
  
  cells_row <- matrix(paste0(t, " (", rowpct, "%)"), nrow = nrow(t), dimnames = dimnames(t))
  cells_col <- matrix(paste0(colpct, "%"),           nrow = nrow(t), dimnames = dimnames(t))
  colnames(cells_col) <- paste0(colnames(t), "_colpct")
  
  cells <- cbind(as.data.table(cells_row), as.data.table(cells_col))
  setcolorder(cells, as.vector(rbind(colnames(t), colnames(cells_col))))  # region, region_colpct, ...
  
  cbind(out, cells)
}

t_year <- make_tab("index_fit_year")
t_age  <- make_tab("age_cat")
t_sex  <- make_tab("gender")
t_eth  <- make_tab("eth_grp")
t_imd  <- make_tab("imd_quintile")

## ---- first row: totals ----
n_fit  <- nrow(fit)
n_zero <- nrow(fit0)
reg_n  <- table(fit0$region)

tot_out <- data.table(
  variable        = "Total",
  level           = "All",
  All_fit         = paste0(n_fit,  " (100%)"),
  All_zero        = paste0(n_zero, " (100%)"),
  All_zero_rowpct = paste0(round(100 * n_zero / n_fit, 1), "%")
)

tot_row <- matrix(paste0(reg_n, " (", round(100 * reg_n / n_zero, 1), "%)"),
                  nrow = 1, dimnames = list(NULL, names(reg_n)))
tot_col <- matrix("100%", nrow = 1, ncol = length(reg_n),
                  dimnames = list(NULL, paste0(names(reg_n), "_colpct")))

tot_cells <- cbind(as.data.table(tot_row), as.data.table(tot_col))
setcolorder(tot_cells, as.vector(rbind(names(reg_n), colnames(tot_col))))

tab_total <- cbind(tot_out, tot_cells)

tab_zero <- rbind(tab_total, t_year, t_age, t_sex, t_eth, t_imd)

print(
  xtable(tab_zero),
  type = "html",
  include.rownames = FALSE,
  file = "output/tbl_zero_value.html"
)