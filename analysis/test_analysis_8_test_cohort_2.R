# load libraries
library(data.table)
library("ggplot2")
library(xtable)
dir.create("output/ta8", recursive = TRUE, showWarnings = FALSE)
fit <- readRDS("output/managed_data_1.rds")
rnd <- function(x) as.integer(round(x / 10) * 10)

#remove value 0 without comparator
#create fit10
fit <- fit[fitvalue != 0 | (fitvalue == 0 & !is.na(comp_grp))]
fit[, adjvalue := fitvalue]
fit[comp_grp  == "less" & fitvalue == 10, adjvalue := 9.9]
fit[, fit10 := adjvalue >= 10]

#Manage ethnicity and IMD
fit[is.na(eth_grp), eth_grp := "Unavailable"]
fit[, eth_grp := factor(
  eth_grp,
  levels = c("White", "Mixed", "Asian", "Black", "Others", "Unavailable")
)]


#remove North East, West Midlands, and NA
fit <- fit[
  !is.na(region) &
    !region %in% c("North East", "West Midlands")
]

saveRDS(fit, "output/managed_data_2_removed_zero_north_east_and_west_midlands.rds")
#fit <- readRDS("managed_data_2_removed_zero_north_east_and_west_midlands.rds")

########################################################################
#look at fit values
plot.n <- fit[adjvalue <=10, .N, keyby=adjvalue]
## For value FIT <=10
fitn <- ggplot(plot.n, aes(x = adjvalue, y = N)) +
  geom_line() +
  geom_point() +
  geom_text(
    data = plot.n[adjvalue <= 10 & adjvalue %% 1 == 0],  # only integers
    aes(label = N),
    vjust = -0.5
  ) +
  scale_x_continuous(
    breaks = -1:10,
    limits = c(-1, 10)
  ) +
  labs(
    x = "FIT value (µgHb/g)",
    y = "Number of FIT"
  ) +
  theme_bw()
ggsave(
  filename = "output/ta8/ta8_fit_negative_graph.png",
  plot = fitn,
  width = 8,
  height = 6,
  dpi = 300
)
print(fitn)

plot.p <- fit[adjvalue >= 10, .(
  N = .N
), by = .(
  fit_bin = pmin(floor(adjvalue / 10) * 10, 400)
)][order(fit_bin)]

fitp <- ggplot(plot.p, aes(x = fit_bin, y = N)) +
  geom_col() +
  scale_x_continuous(
    breaks = seq(10, 400, by = 10),
    limits = c(0, 410),
    expand = c(0, 0)
  ) +
  labs(
    x = "FIT value (µgHb/g)",
    y = "Number of FIT"
  ) +
  theme_bw()
ggsave(
  filename = "output/ta8/ta8_fit_positive_graph.png",
  plot = fitp,
  width = 10,
  height = 6,
  dpi = 300
)
print(fitp)

#######################################################################
##year
fit_year <- fit[, {
  n_false <- sum(fit10 == FALSE, na.rm = TRUE)
  n_true  <- sum(fit10 == TRUE, na.rm = TRUE)
  
  .(
    overall = rnd(.N),
    overall_colpct = round(.N / nrow(fit) * 100),
    
    fitn = rnd(n_false),
    fitn_rowpct = round(n_false / (n_false + n_true) * 100),
    
    fitp = rnd(n_true),
    fitp_rowpct = round(n_true / (n_false + n_true) * 100)
  )
}, keyby = fityear]

##gender
fit_gender <- fit[, {
  n_false <- sum(fit10 == FALSE, na.rm = TRUE)
  n_true  <- sum(fit10 == TRUE, na.rm = TRUE)
  
  .(
    overall = rnd(.N),
    overall_colpct = round(.N / nrow(fit) * 100, 1),
    
    fitn = rnd(n_false),
    fitn_rowpct = round(n_false / (n_false + n_true) * 100, 1),
    
    fitp = rnd(n_true),
    fitp_rowpct = round(n_true / (n_false + n_true) * 100, 1)
  )
}, keyby = gender]

##age_cat
fit_age <- fit[, {
  n_false <- sum(fit10 == FALSE, na.rm = TRUE)
  n_true  <- sum(fit10 == TRUE, na.rm = TRUE)
  
  .(
    overall = rnd(.N),
    overall_colpct = round(.N / nrow(fit) * 100, 1),
    
    fitn = rnd(n_false),
    fitn_rowpct = round(n_false / (n_false + n_true) * 100, 1),
    
    fitp = rnd(n_true),
    fitp_rowpct = round(n_true / (n_false + n_true) * 100, 1)
  )
}, keyby = age_cat]

##region
fit_region <- fit[, {
  n_false <- sum(fit10 == FALSE, na.rm = TRUE)
  n_true  <- sum(fit10 == TRUE, na.rm = TRUE)
  
  .(
    overall = rnd(.N),
    overall_colpct = round(.N / nrow(fit) * 100, 1),
    
    fitn = rnd(n_false),
    fitn_rowpct = round(n_false / (n_false + n_true) * 100, 1),
    
    fitp = rnd(n_true),
    fitp_rowpct = round(n_true / (n_false + n_true) * 100, 1)
  )
}, keyby = region]

fit_eth <- fit[, {
  n_false <- sum(fit10 == FALSE, na.rm = TRUE)
  n_true  <- sum(fit10 == TRUE, na.rm = TRUE)
  
  .(
    overall = rnd(.N),
    overall_colpct = round(.N / nrow(fit) * 100, 1),
    
    fitn = rnd(n_false),
    fitn_rowpct = round(n_false / (n_false + n_true) * 100, 1),
    
    fitp = rnd(n_true),
    fitp_rowpct = round(n_true / (n_false + n_true) * 100, 1)
  )
}, keyby = eth_grp]

fit_imd <- fit[, {
  n_false <- sum(fit10 == FALSE, na.rm = TRUE)
  n_true  <- sum(fit10 == TRUE, na.rm = TRUE)
  
  .(
    overall = rnd(.N),
    overall_colpct = round(.N / nrow(fit) * 100, 1),
    
    fitn = rnd(n_false),
    fitn_rowpct = round(n_false / (n_false + n_true) * 100, 1),
    
    fitp = rnd(n_true),
    fitp_rowpct = round(n_true / (n_false + n_true) * 100, 1)
  )
}, keyby = imd5]


make_tab <- function(dt, var) {
  dt[, {
    n_false <- sum(fit10 == FALSE, na.rm = TRUE)
    n_true  <- sum(fit10 == TRUE, na.rm = TRUE)
    
    .(
      overall        = rnd(.N),
      overall_colpct = round(.N / nrow(dt) * 100, 1),
      fitn           = rnd(n_false),
      fitn_rowpct    = round(n_false / (n_false + n_true) * 100, 1),
      fitp           = rnd(n_true),
      fitp_rowpct    = round(n_true / (n_false + n_true) * 100, 1)
    )
  }, keyby = var][
    , `:=`(variable = var, level = as.character(get(var)))
  ][
    , c("variable", "level", "overall", "overall_colpct",
        "fitn", "fitn_rowpct", "fitp", "fitp_rowpct"), with = FALSE
  ]
}

vars <- c("fityear", "gender", "age_cat", "region", "eth_grp", "imd5")

fit_all <- rbindlist(lapply(vars, make_tab, dt = fit))
total <- fit[, {
  n_false <- sum(fit10 == FALSE, na.rm = TRUE)
  n_true  <- sum(fit10 == TRUE,  na.rm = TRUE)
  .(variable = "Total", level = "", overall = rnd(.N), overall_colpct = 100,
    fitn = rnd(n_false), fitn_rowpct = round(n_false / (n_false + n_true) * 100, 1),
    fitp = rnd(n_true),  fitp_rowpct = round(n_true  / (n_false + n_true) * 100, 1))
}]

fit_all <- rbindlist(list(total, fit_all))
fit_all
print(
  xtable(fit_all),
  type = "html",
  include.rownames = FALSE,
  file = "output/ta8/ta8_demographic_table.html"
)