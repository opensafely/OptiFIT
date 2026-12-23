#COLOFIT -----

#Please refer to supporting document to ensure data set up is appropriate 

#Packages ----
#Installation
library(pROC)
library(rlang)
library(rms)
library(Hmisc)
library(ggplot2)
library(data.table)
library(survival)
library(xtable)
library(here)
library(epitools)
library(sjPlot)
library(lmtest)
library(bit64)
library(multcomp)
library(broom)
dir.create("output/cf3", recursive = TRUE, showWarnings = FALSE)

##Custom functions ----
percent <- function(x, n){
  (x/n)*100
}

`%notlike%` <- Negate(`%ilike%`)

glmsum <- function(x){
  cbind(exp(coef(x)), exp(confint(x)))[-1,]
}

glmsum2 <- function(x){
  cbind(exp(coef(x)), exp(confint(x)))
}

ci.colbind <- function(dt, or, x, y, newvar, dp = 2, sep = "-"){
  dt[, (newvar) := paste0(format(round(get(or), digits = dp), nsmall = dp, trim = T), 
                          " (", 
                          format(round(get(x), digits = dp), nsmall = dp, trim = T), 
                          sep,
                          format(round(get(y), digits = dp), nsmall = dp, trim = T), 
                          ")")]
  dt[, c(or, x, y) := NULL]
}

per.colbind <- function(dt, x, y){
  dt[, paste0(x) := paste0(format(round(get(x), digits = 2), nsmall = 2, trim = T), 
                           " (", format(round(get(y), digits = 2), nsmall = 2, trim = T), ")")]
  dt[, paste0(y) := NULL]
}

per.colbind2 <- function(dt, x, y, dp = 1){
  dt[, paste0(x) := paste0(get(x), 
                           " (", format(round(get(y), digits = dp), nsmall = dp, trim = T), ")")]
  dt[, paste0(y) := NULL]
}

pred.risk <- function(x){
  1-(exp(-x))
}

npat <- function(x){
  x[, .N, by = ALF_PE]
}

#Import data ----
colofit <-readRDS("output/colofit_filtered.rds")
colofit<-as.data.table(colofit)

#Discrimination and calibration  ----
##C-Statistic ----
colofit[, bz := -0.6592014]
colofit[,a := 1.6685765*(age/100)^3 -13.9435406*(age/100)^3 * log(age/100)]
colofit[,f := -1.9965475*(fit_value/100)^(-0.5) - 0.2657153*(fit_value/100)^(-0.5)*log(fit_value/100)]
colofit[,p :=  0.9208493 *log(plt/100)]
colofit[,m := -3.9007829 * (mcv/100)]
colofit[,s := 0.4543275 *(sex == 1)]
colofit[,lp := a+f+p+m+s]
colofit[,colofit_surv_predict := 1 - exp(bz)^exp(a+f+p+m+s)]
bz <- 0.6592014 #and store baseline hazards (was negative in model)
colofit[, bz := 0.6592014] #for validation modelling need to remove the minus from baseline hazards

# Overall calibration intercept ----
m1 <- glm(
  crc_1y ~ offset(log(colofit_surv_predict)),
  family = "poisson",
  data = colofit
)
overall_intercept <- data.table(
  Demographic = "Overall",
  Category = "Overall",
  intercept = coef(m1)[1],
  int.lci = confint(m1)[1],
  int.uci = confint(m1)[2]
)

# Overall calibration slope ----
m2 <- glm(
  crc_1y ~ lp + offset(log(bz)),
  family = "poisson",
  data = colofit
)
overall_slope <- data.table(
  Demographic = "Overall",
  Category = "Overall",
  slope = coef(m2)["lp"],
  slo.lci = confint(m2)["lp", 1],
  slo.uci = confint(m2)["lp", 2]
)

# Combine overall results ----
overall_calibration <- merge(
  overall_intercept,
  overall_slope,
  by = c("Demographic", "Category")
)

demographics <- c("year", "sex",  "agecat", "eth", "imd", "reg")

calibration_list <- list()

for (x in demographics) {
  
  cat("\n====================================\n")
  cat("DEMOGRAPHIC:", x, "\n")
  cat("====================================\n")
  
  check <- colofit[, {
    .(
      N = .N,
      CRC = sum(crc_1y == 1, na.rm = TRUE),
      lp_missing = sum(!is.finite(lp)),
      lp_unique = uniqueN(lp[is.finite(lp)]),
      predict_missing = sum(!is.finite(colofit_surv_predict)),
      predict_zero = sum(colofit_surv_predict == 0, na.rm = TRUE),
      bz_missing = sum(!is.finite(bz)),
      bz_zero = sum(bz == 0, na.rm = TRUE),
      bz_negative = sum(bz < 0, na.rm = TRUE)
    )
  }, by = .(Category = get(x))]
  
  print(check)
}

for (x in demographics) {

  cat("\nChecking confidence intervals:", x, "\n")

  result <- colofit[, {

    m1 <- glm(
      crc_1y ~ offset(log(colofit_surv_predict)),
      family = poisson,
      data = .SD
    )

    m2 <- glm(
      crc_1y ~ lp + offset(log(bz)),
      family = poisson,
      data = .SD
    )

    ci1 <- tryCatch(
      confint(m1),
      error = function(e) e
    )

    ci2 <- tryCatch(
      confint(m2),
      error = function(e) e
    )

    .(
      N = .N,
      CRC = sum(crc_1y == 1),
      ci1_success = !inherits(ci1, "error"),
      ci2_success = !inherits(ci2, "error"),
      ci1_dimensions = if (inherits(ci1, "error")) NA_character_
                       else paste(dim(ci1), collapse = " x "),
      ci2_dimensions = if (inherits(ci2, "error")) NA_character_
                       else paste(dim(ci2), collapse = " x ")
    )

  }, by = .(Category = get(x))]

  result[, Demographic := x]

  print(result)
}

################################################################
for (x in demographics) {
  cat("Calculating calibration:", x, "\n")
  result <- colofit[, {
    # Calibration intercept
    m1 <- glm(
      crc_1y ~ offset(log(colofit_surv_predict)),
      family = "poisson",
      data = .SD
    )
    # Calibration slope
    m2 <- glm(
      crc_1y ~ lp + offset(log(bz)),
      family = "poisson",
      data = .SD
    )
    ci1 <- confint(m1)
    ci2 <- confint(m2)
    .(
      intercept = coef(m1),
      int.lci = ci1[1, 1],
      int.uci = ci1[1, 2],
      
      slope = coef(m2),
      slo.lci = ci2["lp", 1],
      slo.uci = ci2["lp", 2]
    )
  }, by = .(Category = get(x))]
  result[, Demographic := x]
  calibration_list[[x]] <- result
}

# Combine demographic results
tabis <- rbindlist(calibration_list, use.names = TRUE)

# Add overall calibration results
tabis <- rbind(
  overall_calibration,
  tabis,
  fill = TRUE
)

saveRDS(tabis, "output/cf3/cf3_calibration.rds")
print(
  xtable(tabis),
  type = "html",
  include.rownames = FALSE,
  file = "output/cf3/cf3_calibration.html"
)