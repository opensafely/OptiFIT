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

tab_N   <- tab[, c("row_label", "Total",                  paste0("N_",      regions)), with = FALSE]
tab_row <- tab[, c("row_label",                           paste0("rowpct_", regions)), with = FALSE]
tab_col <- tab[, c("row_label", "Total_colpct",           paste0("colpct_", regions)), with = FALSE]

# give every table a column called Total that shows that table's own measure
tab_row[, Total := 100]                      # row % always adds to 100 across regions
setnames(tab_col, "Total_colpct", "Total")   # column % for the Total column

setcolorder(tab_row, c("row_label", "Total"))
setcolorder(tab_col, c("row_label", "Total"))

setnames(tab_N,   sub("^N_",      "", names(tab_N)))
setnames(tab_row, sub("^rowpct_", "", names(tab_row)))
setnames(tab_col, sub("^colpct_", "", names(tab_col)))

print(
  xtable(tab_N),
  type = "html",
  include.rownames = FALSE,
  file = "output/tbl_value_distribution_among_region_valueonly_2.html"
)
print(
  xtable(tab_row),
  type = "html",
  include.rownames = FALSE,
  file = "output/tbl_value_distribution_among_region_rowpct_2.html"
)
print(
  xtable(tab_col),
  type = "html",
  include.rownames = FALSE,
  file = "output/tbl_value_distribution_among_region_colpct_2.html"
)



################################################################################################################
fit3 <- fit2[!(index_fit_value == 0 & fit_comparator == "")]

long2 <- rbind(
  fit3[, .(row_label = "Total", region)],            # every patient, labelled "Total"
  fit3[!is.na(row_label), .(row_label, region)]      # patients with a category label
)
cnt2 <- long2[, .N, keyby = .(row_label, region)]
cnt2[, rowpct := round(N / sum(N) * 100, 1), by = row_label]
cnt2[, colpct := round(N / N[row_label == "Total"] * 100, 1), by = region]

tab2 <- dcast(cnt2, row_label ~ region,
             value.var = c("N", "rowpct", "colpct"), fill = 0)

tot2 <- cnt2[, .(Total = sum(N)), keyby = row_label]
tot2[, Total_colpct := round(Total / Total[row_label == "Total"] * 100, 1)]

tab2 <- merge(tot2, tab2, by = "row_label")

regions2 <- sort(unique(cnt2$region))

setcolorder(tab2, c("row_label", "Total", "Total_colpct",
                   as.vector(rbind(paste0("N_",      regions2),
                                   paste0("rowpct_", regions2),
                                   paste0("colpct_", regions2)))))


lab_order <- c("Total",
               "0: no comparator", "<0", "=0", ">0",
               as.vector(rbind(paste0("<", vals), paste0("=", vals), paste0(">", vals))))

tab2 <- tab2[order(match(row_label, lab_order))]

print(
  xtable(tab2),
  type = "html",
  include.rownames = FALSE,
  file = "output/tbl_value_distribution_among_region_no_zero.html"
)

tab_N2   <- tab2[, c("row_label", "Total",                  paste0("N_",      regions2)), with = FALSE]
tab_row2 <- tab2[, c("row_label",                           paste0("rowpct_", regions2)), with = FALSE]
tab_col2 <- tab2[, c("row_label", "Total_colpct",           paste0("colpct_", regions2)), with = FALSE]

# give every table a column called Total that shows that table's own measure
tab_row2[, Total := 100]                      # row % always adds to 100 across regions
setnames(tab_col2, "Total_colpct", "Total")   # column % for the Total column

setcolorder(tab_row2, c("row_label", "Total"))
setcolorder(tab_col2, c("row_label", "Total"))

setnames(tab_N2,   sub("^N_",      "", names(tab_N2)))
setnames(tab_row2, sub("^rowpct_", "", names(tab_row2)))
setnames(tab_col2, sub("^colpct_", "", names(tab_col2)))

print(
  xtable(tab_N2),
  type = "html",
  include.rownames = FALSE,
  file = "output/tbl_value_distribution_among_region_valueonly_2nozero.html"
)
print(
  xtable(tab_row2),
  type = "html",
  include.rownames = FALSE,
  file = "output/tbl_value_distribution_among_region_rowpct_2nozero.html"
)
print(
  xtable(tab_col2),
  type = "html",
  include.rownames = FALSE,
  file = "output/tbl_value_distribution_among_region_colpct_2nozero.html"
)

