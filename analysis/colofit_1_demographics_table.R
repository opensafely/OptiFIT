#COLOFIT -----

#Please refer to supporting document to ensure data set up is appropriate 

#Packages ----
#Installation
install.packages("data.table")
install.packages("survival")
install.packages("pROC")
install.packages("rms")
install.packages("Hmisc")
install.packages("devtools")
install.packages("CalibrationCurves")
install.packages("ggplot2")
install.packages("survival")
install.packages("rlang")
install.packages("xtable")
install.packages("dcurves")
install.packages("rmda")
install.packages("ggplot2")
install.packages("here")
install.packages("epitools")
install.packages("sjPlot")
install.packages("lmtest")
install.packages('bit64')
install.packages("multcomp")
install.packages("mfp")
install.packages("broom")
install.packages("rms")

library(pROC)
library(rlang)
library(rms)
library(Hmisc)
library(devtools)
library(ggplot2)
library(CalibrationCurves)
library(data.table)
library(survival)
library(xtable)
library(dcurves)
library(ggplot2)
library(here)
library(epitools)
library(sjPlot)
library(lmtest)
library(bit64)
library(multcomp)
library(mfp)
library(broom)
library(rms)
dir.create("output/cf1", recursive = TRUE, showWarnings = FALSE)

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

#Apply the algorithm ----

colofit[, bz := -0.6592014]
colofit[,a := 1.6685765*(age/100)^3 -13.9435406*(age/100)^3 * log(age/100)]
colofit[,f := -1.9965475*(fit_value/100)^(-0.5) - 0.2657153*(fit_value/100)^(-0.5)*log(fit_value/100)]
colofit[,p :=  0.9208493 *log(plt/100)]
colofit[,m := -3.9007829 * (mcv/100)]
colofit[,s := 0.4543275 *(sex == 1)]
colofit[,lp := a+f+p+m+s]
colofit[,colofit_surv_predict := 1 - exp(bz)^exp(a+f+p+m+s)]

#Demographics tables ----
#Optional for generation of Tables by demographics, FIT result (i.e. <10 or >=10) and CRC
i <- 1
for (x in var.names){
  tab0 <- colofit[, .N, keyby = get(x)]
  tab0[, perc := (N/nrow(colofit))*100]
  tab0.1 <- colofit[fit10 == 1, .N, keyby = get(x)]
  setnames(tab0.1, "N", "fit10")
  tab0.2 <- colofit[crc_1y == T, .N, keyby = get(x)]
  setnames(tab0.2, "N", "crc")
  tab0 <- merge(tab0, tab0.1)
  tab0 <- merge(tab0, tab0.2)
  tab0[, fit10_per := percent(fit10, N)]
  tab0[, crc_per := percent(crc, N)]
  if (i == 1) {
    tab1 <- copy(tab0)
  } else {
    tab1 <- rbind(tab1, tab0, use.names = F)
  }
  i <- i + 1
}
tab0 <- as.data.table(cbind("Overall", colofit[, .N,], 100))
tab0[, N := as.numeric(V2)]
tab0[, perc := as.numeric(V3)]
tab0[, fit10 := colofit[fit10 == 1, .N]]
tab0[, crc := colofit[crc_1y == T, .N]]
tab0[, fit10_per := percent(fit10, N)]
tab0[, crc_per := percent(crc, N)]
tab0[, c("V2", "V3") := NULL]
tab1 <- rbind(tab0, tab1, use.names = F)
tab1[, N := as.integer(N)]
per.colbind2(tab1, "N", "perc")
per.colbind2(tab1, "fit10", "fit10_per")
per.colbind2(tab1, "crc", "crc_per")
print(xtable(tab1, digits = 4),
      type = "html",
      file = ("output/cf1/cf1_table1_demographics.html"),
      include.rownames = F)

##Demographics by sex


#Males
i <- 1
temp <- colofit[sex == 1,]
for (x in var.names){
  tab0 <- temp[, .N, keyby = get(x)]
  tab0[, perc := (N/nrow(temp))*100]
  tab0.1 <- temp[fit10 == 1, .N, keyby = get(x)]
  setnames(tab0.1, "N", "fit10")
  tab0.2 <- temp[crc_1y == T, .N, keyby = get(x)]
  setnames(tab0.2, "N", "crc")
  tab0 <- merge(tab0, tab0.1)
  tab0 <- merge(tab0, tab0.2)
  tab0[, fit10_per := percent(fit10, N)]
  tab0[, crc_per := percent(crc, N)]
  if (i == 1) {
    tab1 <- copy(tab0)
  } else {
    tab1 <- rbind(tab1, tab0, use.names = F)
  }
  i <- i + 1
}
tab0 <- as.data.table(cbind("Overall", temp[, .N,], 100))
tab0[, N := as.numeric(V2)]
tab0[, perc := as.numeric(V3)]
tab0[, fit10 := temp[fit10 == 1, .N]]
tab0[, crc := temp[crc_1y == T, .N]]
tab0[, fit10_per := percent(fit10, N)]
tab0[, crc_per := percent(crc, N)]
tab0[, c("V2", "V3") := NULL]
tab1 <- rbind(tab0, tab1, use.names = F)
tab1[, N := as.integer(N)]
per.colbind2(tab1, "N", "perc")
per.colbind2(tab1, "fit10", "fit10_per")
per.colbind2(tab1, "crc", "crc_per")
print(xtable(tab1, digits = 4),
      type = "html",
      file = ("output/cf1/cf1_table1_demographics_male.html"),
      include.rownames = F)

#Females
i <- 1
temp <- colofit[sex == 2,]
for (x in var.names){
  tab0 <- temp[, .N, keyby = get(x)]
  tab0[, perc := (N/nrow(temp))*100]
  tab0.1 <- temp[fit10 == 1, .N, keyby = get(x)]
  setnames(tab0.1, "N", "fit10")
  tab0.2 <- temp[crc_1y == T, .N, keyby = get(x)]
  setnames(tab0.2, "N", "crc")
  tab0 <- merge(tab0, tab0.1)
  tab0 <- merge(tab0, tab0.2)
  tab0[, fit10_per := percent(fit10, N)]
  tab0[, crc_per := percent(crc, N)]
  if (i == 1) {
    tab1 <- copy(tab0)
  } else {
    tab1 <- rbind(tab1, tab0, use.names = F)
  }
  i <- i + 1
}
tab0 <- as.data.table(cbind("Overall", temp[, .N,], 100))
tab0[, N := as.numeric(V2)]
tab0[, perc := as.numeric(V3)]
tab0[, fit10 := temp[fit10 == 1, .N]]
tab0[, crc := temp[crc_1y == T, .N]]
tab0[, fit10_per := percent(fit10, N)]
tab0[, crc_per := percent(crc, N)]
tab0[, c("V2", "V3") := NULL]
tab1 <- rbind(tab0, tab1, use.names = F)
tab1[, N := as.integer(N)]
per.colbind2(tab1, "N", "perc")
per.colbind2(tab1, "fit10", "fit10_per")
per.colbind2(tab1, "crc", "crc_per")
print(xtable(tab1, digits = 4),
      type = "html",
      file = ("output/cf1/cf1_table1_demographics_female.html"),
      include.rownames = F)


remove(tab0, tab0.1, tab0.2, tab1)



