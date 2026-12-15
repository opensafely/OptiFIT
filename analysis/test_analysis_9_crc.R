# load libraries
library(data.table)
library("ggplot2")
library(xtable)
dir.create("output/ta9", recursive = TRUE, showWarnings = FALSE)
fit <- readRDS("output/managed_data_2_removed_zero_north_east_and_west_midlands.rds")
crc <- data.table::fread(here::here("output", "dataset_crc.csv.gz"))


