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
  t_all <- table(factor(fit[[v]],  levels = lv))
  t      <- table(fit0[[v]], fit0$region)
  total  <- rowSums(t)
  rowpct <- round(100 * prop.table(t, 1), 1)
  colpct <- round(100 * prop.table(t, 2), 1)   # column %: share of each region's patients in each category
  
  out <- data.table(
    variable = v,
    level    = rownames(t),
    All_fit  = paste0(as.integer(t_all), " (", round(100 * as.integer(t_all) / sum(t_all), 1), "%)"),
    Total    = paste0(total, " (", round(100 * total / sum(total), 1), "%)")
  )
  cells_row <- matrix(paste0(t, " (", rowpct, "%)"), nrow = nrow(t), dimnames = dimnames(t))
  cells_col <- matrix(paste0(colpct, "%"),           nrow = nrow(t), dimnames = dimnames(t))
  colnames(cells_col) <- paste0(colnames(t), "_colpct")
  
  cbind(out, as.data.table(cells_row), as.data.table(cells_col))
}

t_year <- make_tab("index_fit_year")
t_age  <- make_tab("age_cat")
t_sex  <- make_tab("gender")
t_eth  <- make_tab("eth_grp")
t_imd  <- make_tab("imd_quintile")

tab_zero <- rbind(t_year, t_age, t_sex, t_eth, t_imd)

print(
  xtable(tab_zero),
  type = "html",
  include.rownames = FALSE,
  file = "output/tbl_zero_value.html"
)