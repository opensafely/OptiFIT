# load libraries
library(data.table)
library("ggplot2")
library(xtable)
library(lubridate)
rnd <- function(x) as.integer(round(x / 10) * 10)
dir.create("output/ta14", recursive = TRUE, showWarnings = FALSE)
fit <- readRDS("output/managed_data_4_crc.rds")

fit[, c("index_hb_code", "index_hb_ub", "index_hb_lb", "hb_comparator",
        "index_plt_code", "index_plt_ub", "index_plt_lb", "plt_comparator",
        "index_mcv_code", "index_mcv_ub", "index_mcv_lb", "mcv_comparator") := NULL]

setnames(fit,
         c("index_hb_date", "index_hb_value",
           "index_plt_date", "index_plt_value",
           "index_mcv_date", "index_mcv_value"),
         c("hbdate", "hb", "pltdate", "plt", "mcvdate", "mcv"))

#hb
fit[hb > 250, hb := hb/10]
fit[hb < 30, hb:= hb*10]
fit[hb > 250 | hb < 30, `:=`(
  hb = NA_real_,
  hbdate = as.Date(NA)
)]

#plt

