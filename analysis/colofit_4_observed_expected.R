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
dir.create("output/cf4", recursive = TRUE, showWarnings = FALSE)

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

nrow(colofit)

summary(colofit$fu_days)
table(colofit$crc_1y, useNA = "always")

sf

sf$time[1]
tail(sf$time, 10)

max(sf$time, na.rm = TRUE)

colofit[, .(
  N = .N,
  min_fu = min(fu_days, na.rm = TRUE),
  median_fu = median(fu_days, na.rm = TRUE),
  max_fu = max(fu_days, na.rm = TRUE),
  n_365 = sum(fu_days >= 365, na.rm = TRUE),
  n_36525 = sum(fu_days >= 365.25, na.rm = TRUE)
)]


# Overall observed CRC risk
sf <- survfit(
  Surv(time = fu_days, event = crc_1y) ~ 1,
  data = colofit,
  id = id
)
surv365 <- summary(sf, time = 365.25)
obs <- 1 - surv365$surv
se_obs <- surv365$std.err

# Overall expected CRC risk
exp <- colofit[, mean(colofit_surv_predict)]

# Overall observed-to-expected ratio
oe <- obs / exp
se_oe <- se_obs / exp

# Overall O/E results
overall_oe <- data.table(
  Demographic = "Overall",
  Category = "Overall",
  obs = obs,
  exp = exp,
  oe = oe,
  se_oe = se_oe,
  oe.lci = oe - (1.96 * se_oe),
  oe.uci = oe + (1.96 * se_oe)
)
overall_oe

demographics <- c("year", "sex",  "agecat", "eth", "imd", "reg")
oe_list <- list()

for (x in demographics) {
  
  cat("\nChecking:", x, "\n")
  
  colofit[, {
    
    sf <- survfit(
      Surv(time = fu_days, event = crc_1y) ~ 1,
      data = .SD,
      id = id
    )
    
    surv365 <- summary(sf, time = 365.25)
    
    if (is.null(surv365$std.err) || length(surv365$std.err) == 0) {
      
      cat(
        "PROBLEM:",
        x, "=",
        as.character(.BY$Category),
        "| N =", .N,
        "| CRC =", sum(crc_1y == 1, na.rm = TRUE),
        "\n"
      )
    }
    
    NULL
    
  }, by = .(Category = get(x))]
}

for (x in demographics) {
  cat("Calculating O/E:", x, "\n")
  result <- colofit[, {
    sf <- survfit(
      Surv(time = fu_days, event = crc_1y) ~ 1,
      data = .SD,
      id = id
    )
    surv365 <- summary(sf, time = 365.25)
    .(
      obs = 1 - surv365$surv,
      se = surv365$std.err,
      exp = mean(colofit_surv_predict)
    )
  }, by = .(Category = get(x))]
  result[, Demographic := x]
  result[, oe := obs / exp]
  result[, se_oe := se / exp]
  result[, oe.lci := oe - (1.96 * se_oe)]
  result[, oe.uci := oe + (1.96 * se_oe)]
  oe_list[[x]] <- result
}

taboe <- rbindlist(oe_list, use.names = TRUE)

# Add overall results
oe_table <- rbind(
  overall_oe,
  taboe,
  fill = TRUE
)

saveRDS(oe_table, "output/cf4/cf4_obs_exp.rds")
print(
  xtable(oe_table),
  type = "html",
  include.rownames = FALSE,
  file = "output/cf4/cf4_obs_exp.html"
)