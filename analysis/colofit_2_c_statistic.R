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
dir.create("output/cf2", recursive = TRUE, showWarnings = FALSE)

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

var.names <- c("sex",  "agecat", "imd", "year")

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

demographics <- c("sex", "agecat", "year", "imd", "eth", "reg")
cstat_list <- list()

for (x in demographics) {
  cat("Calculating C-statistic:", x, "\n")
  result <- colofit[, {
    fit <- concordance(
      Surv(fu_days, crc_1y) ~ I(-colofit_surv_predict)
    )
    .(
      c_stat = fit$concordance,
      var = fit$var
    )
  }, by = .(Category = get(x))]
  result[, Demographic := x]
  cstat_list[[x]] <- result
}

caltab <- rbindlist(cstat_list, use.names = TRUE)

caltab[, se := sqrt(var)]
caltab[, cs.lci := c_stat - (1.96 * se)]
caltab[, cs.uci := c_stat + (1.96 * se)]
caltab[, c("var", "se") := NULL]

n_list <- list()

# Overall sample size
n_list[["Overall"]] <- data.table(
  Demographic = "Overall",
  Category = "Overall",
  N = nrow(colofit)
)

# Sample size by demographic category
for (x in demographics) {
  n <- colofit[, .(N = .N),
               by = .(Category = get(x))]
  n[, Demographic := x]
  n_list[[x]] <- n
}

# Combine sample sizes
n_table <- rbindlist(n_list, use.names = TRUE, fill = TRUE)

# Calculate overall C-statistics
cstat <- concordance(
  Surv(fu_days, crc_1y) ~ I(-colofit_surv_predict),
  data = colofit
)
cs <- cstat$concordance
se <- sqrt(cstat$var)

overall_cstat <- data.table(
  Demographic = "Overall",
  Category = "Overall",
  N = nrow(colofit),
  c_stat = cs,
  cs.lci = cs - (1.96 * se),
  cs.uci = cs + (1.96 * se)
)

caltab[, Category := as.character(Category)]
n_table[, Category := as.character(Category)]
overall_cstat[, Category := as.character(Category)]

# Merge subgroup sample sizes
caltab <- merge(
  caltab,
  n_table,
  by = c("Demographic", "Category"),
  all.x = TRUE
)

# Add overall C-statistic row
caltab <- rbind(
  overall_cstat,
  caltab,
  fill = TRUE
)

setcolorder(caltab, c(
  "Demographic",
  "Category",
  "N",
  setdiff(names(caltab), c("Demographic", "Category", "N"))
))

saveRDS(caltab, "output/cf2/cf2_cstat.rds")
print(
  xtable(caltab),
  type = "html",
  include.rownames = FALSE,
  file = "output/cf2/cf2_cstat.html"
)