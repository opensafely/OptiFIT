# load libraries
library(data.table)
library("ggplot2")
library(xtable)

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
  index_fit_value == 20, "20.00",
  index_fit_value > 20 & index_fit_value < 40, "20.01-39.99",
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
    "20.00",
    "20.01-39.99",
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


fit2 <- fit[gender != "I"]

fit2[region == "" | is.na(region), region := "missing"]

vals <- c(1:10, 20, 100, 200, 400)     # the values you listed besides 0

fit2[, row_label := NA_character_]

# value 0: four separate rows
fit2[index_fit_value == 0 & fit_comparator == "",                row_label := "0: no comparator"]
fit2[index_fit_value == 0 & fit_comparator %in% c("<", "<="),    row_label := "<0"]
fit2[index_fit_value == 0 & fit_comparator %in% c("=", "~"),     row_label := "=0"]
fit2[index_fit_value == 0 & fit_comparator %in% c(">", ">="),    row_label := ">0"]

# all other values: "", "=" and "~" are combined as one "equal" row
fit2[index_fit_value %in% vals & fit_comparator %in% c("<", "<="),      row_label := paste0("<", index_fit_value)]
fit2[index_fit_value %in% vals & fit_comparator %in% c("", "=", "~"),   row_label := paste0("=", index_fit_value)]
fit2[index_fit_value %in% vals & fit_comparator %in% c(">", ">="),      row_label := paste0(">", index_fit_value)]

long <- rbind(
  fit2[, .(row_label = "Total", region)],            # every patient, labelled "Total"
  fit2[!is.na(row_label), .(row_label, region)]      # patients with a category label
)
cnt <- long[, .N, keyby = .(row_label, region)]
cnt[, rowpct := round(N / sum(N) * 100, 1), by = row_label]
cnt[, colpct := round(N / N[row_label == "Total"] * 100, 1), by = region]

tab <- dcast(cnt, row_label ~ region,
             value.var = c("N", "rowpct", "colpct"), fill = 0)

tot <- cnt[, .(Total = sum(N)), keyby = row_label]
tot[, Total_colpct := round(Total / Total[row_label == "Total"] * 100, 1)]

tab <- merge(tot, tab, by = "row_label")

regions <- sort(unique(cnt$region))

setcolorder(tab, c("row_label", "Total", "Total_colpct",
                   as.vector(rbind(paste0("N_",      regions),
                                   paste0("rowpct_", regions),
                                   paste0("colpct_", regions)))))


lab_order <- c("Total",
               "0: no comparator", "<0", "=0", ">0",
               as.vector(rbind(paste0("<", vals), paste0("=", vals), paste0(">", vals))))

tab <- tab[order(match(row_label, lab_order))]

print(
  xtable(tab),
  type = "html",
  include.rownames = FALSE,
  file = "output/tbl_value_distribution_among_region.html"
)
