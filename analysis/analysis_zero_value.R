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
  ethnicity %in% c("A", "B", "C"), "White",
  ethnicity %in% c("D", "E", "F", "G"), "Mixed",
  ethnicity %in% c("H", "J", "K", "L"), "Asian",
  ethnicity %in% c("M", "N", "P"), "Black",
  ethnicity %in% c("R", "S", "Z"), "Others",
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
  t      <- table(fit0[[v]], fit0$region)
  total  <- rowSums(t)
  rowpct <- round(100 * prop.table(t, 1), 1)
  
  out <- data.table(
    variable = v,
    level    = rownames(t),
    Total    = paste0(total, " (", round(100 * total / sum(total), 1), "%)")
  )
  cells <- matrix(paste0(t, " (", rowpct, "%)"), nrow = nrow(t), dimnames = dimnames(t))
  cbind(out, as.data.table(cells))
}

t_year <- make_tab("index_fit_year")
t_comp <- make_tab("comp_grp")
t_age  <- make_tab("age_cat")
t_sex  <- make_tab("gender")
t_eth  <- make_tab("eth_grp")
t_imd  <- make_tab("imd_quintile")

tab_zero <- rbind(t_year, t_comp, t_age, t_sex, t_eth, t_imd)

print(
  xtable(tab_zero),
  type = "html",
  include.rownames = FALSE,
  file = "output/tbl_zero_value.html"
)