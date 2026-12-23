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

#Discrimination and calibration  ----
##C-Statistic ----
bz <- 0.6592014 #and store baseline hazards (was negative in model)
colofit[, bz := 0.6592014] #for validation modelling need to remove the minus from aseline hazards

#For COLOFIT
cstat <- concordance(Surv(fu_days, crc_1y) ~ I(-colofit_surv_predict),
                     data = colofit) 
cs <- cstat$concordance
se <- sqrt(cstat$var)

cs_tab <- data.table(
  Demographic = "Overall",
  cstat = cs,
  cs.lci = cs - (se * 1.96),
  cs.uci = cs + (se * 1.96)
)

calib.tte <- copy(cs_tab)


##Calibration intercept (slope fixed to 1)  -----
m1 <- glm(crc_1y ~ offset(log(colofit_surv_predict)), family= "poisson", data = colofit)
m2 <- glm(crc_1y ~ lp + offset(log(bz)), family= "poisson", data = colofit)

calib.tte[, intercept := as.data.table(m1$coef)][
  , int.lci := as.data.table(confint(m1)[1])][
    , int.uci := as.data.table(confint(m1)[2])]
#slope
m2$coef[2]
calib.tte[, slope := as.data.table(m2$coef[2])][
  , slo.lci := as.data.table(confint(m2)[2, 1])][
    , slo.uci := as.data.table(confint(m2)[2, 2])]

##Observed/expected ratio - using KM for observed ----
obs <- 1 - (summary(survfit(Surv(time = fu_days, event = crc_1y) ~  1, data = colofit, id = id), time = 365)$surv)
se_obs <- summary(survfit(Surv(time = fu_days, event = crc_1y) ~  1, data = colofit, id = id), time = 365)$std.err
exp <- colofit[, mean(colofit_surv_predict)]
oe <- obs/exp #overall observed over expected ratio
se_oe <- se_obs/exp
calib.tte[, oe := oe][, oe.lci := oe - (1.96*se_oe)][, oe.uci := oe + (1.96*se_oe)]

#now group into deciles for plot
calib <- copy(colofit)
calib[, decile := cut(colofit_surv_predict,
                      breaks = quantile(colofit_surv_predict, probs = seq(0, 1, by = 0.1)),
                      include.lowest = TRUE)]

m3 <- glm(crc_1y ~ -1+ decile + offset(log(colofit_surv_predict)), family = "poisson", data = calib)

# # REVIEW THIS Calculate observed and expected per decile
# cal_table <- data.table(decile = levels(calib$decile),
#                         obs = 1 - summary(survfit(Surv(time = fu_days, event = crc_1y) ~ decile, 
#                                                   data = calib, id = id),
#                                           time = 365.25)$surv)
# pred <-  calib[, mean(colofit_surv_predict), keyby = decile]
# setnames(pred, "V1", "pred")
# cal_table <- merge(cal_table, pred)
# 
# m3oe <- exp(coef(m3))
# cal_table[, oe := obs/pred] #similar o/e either method for both groups
# cal_table[, m3oe := as.data.table(m3oe)]
# cal_table[, predicted_adjusted := pred * m3oe]
# 
# 
# #original plot using data itself
# ggplot(cal_table, aes(x = pred, y = obs)) +
#   geom_point(size = 2) +
#   geom_smooth(method = "loess", se = TRUE, color = "blue") +
#   geom_abline(intercept = 0, slope = 1, colour = "black", linetype = "dashed") +
#   #xlim(0, 1) +
#   #ylim(0, 1) +
#   labs(
#     x = "Predicted risk",
#     y = "Observed risk",
#     title = "Calibration Plot") +  
#   theme_minimal()
# 
# ggsave(last_plot(), file = "plots/calibration_plot.tiff")
# 
# 
# ggplot(cal_table, aes(x = pred, y = obs)) +
#   geom_point(size = 2) +
#   geom_smooth(method = "loess", se = TRUE, color = "blue") +
#   geom_abline(intercept = 0, slope = 1, colour = "black", linetype = "dashed") +
#  xlim(0, 0.05) +
#   ylim(0, 0.05) +
#   labs(
#     x = "Predicted risk",
#     y = "Observed risk",
#     title = "Calibration Plot") +  
#   theme_minimal()
# 
# ggsave(last_plot(), file = "plots/calibration_plot_zoomed.tiff")
# 
# 
# 
# #plot using poisson model
# ggplot(cal_table, aes(x = pred, y = obs)) +
#   geom_point(size = 2) +
#   geom_line(aes(y = predicted_adjusted), color = "blue") +
#   geom_abline(intercept = 0, slope = 1, colour = "black", linetype = "dashed") +
#   #xlim(0, 1) +
#   #ylim(0, 1) +
#   labs(
#     x = "Predicted risk",
#     y = "Observed risk",
#     title = "Calibration Plot") +  
#   theme_minimal()
# 
# ggsave(last_plot(), file = "plots/calibration_plot_poisson.tiff")
######################### 22/12 #########################
##Calibration by demographics ----
demographics<-c("sex", "agecat", "year") #add eth imd

## c-statistic
i <- 1
for (x in demographics){
  cstat <- colofit[, .(c_stat = concordance(Surv(fu_days, crc_1y) ~ I(-colofit_surv_predict))$concordance), keyby = get(x)]
  var <- colofit[, .(var = concordance(Surv(fu_days, crc_1y) ~ I(-colofit_surv_predict))$var), keyby = get(x)]
  cs_tab <- merge(cstat, var)
  if (i == 1) {
    caltab <- copy(cs_tab)
  } else {
    caltab <- rbind(caltab, cs_tab, use.names = F)
  }
  i <- i + 1
}
setnames(caltab, "get", "Demographic")
caltab[,
       se := sqrt(var)][,
                        cs.lci := c_stat - (se * 1.96)][, 
                                                        cs.uci := c_stat + (se * 1.96)
                        ]
caltab[, c("se", "var") := NULL]


##
i <- 1
for (x in demographics){
  int <- colofit[, .(m1 = .(glm(crc_1y ~ offset(log(colofit_surv_predict)),
                                family = "poisson",
                                data = .SD)
  )),
  keyby = get(x)]
  int[,
      intercept := coef(m1[[1]])[1],
      keyby = get
  ][,
    int.lci := confint(m1[[1]])[1],  # lower CI
    keyby = get
  ][,
    int.uci := confint(m1[[1]])[2],  # upper CI
    keyby = get
  ]
  
  #slope
  slope <- colofit[, .(m2 = .(glm(crc_1y ~ lp + offset(log(bz)), 
                                  family = "poisson",
                                  data = .SD)
  )),
  keyby = get(x)]
  slope[,
        slope := coef(m2[[1]])["lp"],     #lp/slope coef
        keyby = get
  ][,
    slo.lci := confint(m2[[1]])["lp", 1],  # lower CI
    keyby = get
  ][,
    slo.uci := confint(m2[[1]])["lp", 2],  # upper CI
    keyby = get
  ]
  
  tab <- merge(int, slope)
  if (i == 1) {
    tabis <- copy(tab)
  } else {
    tabis <- rbind(tabis, tab, use.names = F)
  }
  i <- i + 1
}
setnames(tabis, "get", "Demographic")
tabis[, c("m1", "m2") := NULL]
caltab <- merge(caltab, tabis)

#Observed/Expected 
i <- 1
for (x in demographics){
  oe <- colofit[, {
    sf <- survfit(Surv(time = fu_days, event = crc_1y) ~ 1, data = .SD, id = id)
    .(obs = 1 - summary(sf, time = 365)$surv,
      se  = summary(sf, time = 365)$std.err,
      exp = mean(colofit_surv_predict))
  },
  keyby = get(x)
  ]
  oe[, oe := obs/exp]
  oe[, se_oe := se/exp]
  oe[, oe.lci := oe - (1.96*se_oe)]
  oe[, oe.uci := oe + (1.96*se_oe)]
  #table building
  if (i == 1) {
    taboe <- copy(oe)
  } else {
    taboe <- rbind(taboe, oe)
  }
  i <- i + 1
}
setnames(taboe, "get", "Demographic")
caltab <- merge(caltab, taboe) #keep taboe if need obs or expected again
caltab[, c("obs", "se", "exp", "se_oe") := NULL]
calib.tte[, exp.int:=exp(intercept)]
caltab[, exp.int := exp(intercept)] #can approximate CIs by exp the int.lci and int.uci later if required
setnames(caltab, "c_stat", "cstat")
caltab1 <- rbind(calib.tte, caltab)


## Calibration by IMD ----
imd<-c("imd_cat")


## c-statistic
i <- 1
for (x in imd){
  cstat <- colofit[, .(c_stat = concordance(Surv(fu_days, crc_1y) ~ I(-colofit_surv_predict))$concordance), keyby = get(x)]
  var <- colofit[, .(var = concordance(Surv(fu_days, crc_1y) ~ I(-colofit_surv_predict))$var), keyby = get(x)]
  cs_tab <- merge(cstat, var)
  if (i == 1) {
    caltab <- copy(cs_tab)
  } else {
    caltab <- rbind(caltab, cs_tab, use.names = F)
  }
  i <- i + 1
}
setnames(caltab, "get", "Demographic")
caltab[,
       se := sqrt(var)][,
                        cs.lci := c_stat - (se * 1.96)][, 
                                                        cs.uci := c_stat + (se * 1.96)
                        ]
caltab[, c("se", "var") := NULL]


##
i <- 1
for (x in imd){
  int <- colofit[, .(m1 = .(glm(crc_1y ~ offset(log(colofit_surv_predict)),
                                family = "poisson",
                                data = .SD)
  )),
  keyby = get(x)]
  int[,
      intercept := coef(m1[[1]])[1],
      keyby = get
  ][,
    int.lci := confint(m1[[1]])[1],  # lower CI
    keyby = get
  ][,
    int.uci := confint(m1[[1]])[2],  # upper CI
    keyby = get
  ]
  
  #slope
  slope <- colofit[, .(m2 = .(glm(crc_1y ~ lp + offset(log(bz)), 
                                  family = "poisson",
                                  data = .SD)
  )),
  keyby = get(x)]
  slope[,
        slope := coef(m2[[1]])["lp"],     #lp/slope coef
        keyby = get
  ][,
    slo.lci := confint(m2[[1]])["lp", 1],  # lower CI
    keyby = get
  ][,
    slo.uci := confint(m2[[1]])["lp", 2],  # upper CI
    keyby = get
  ]
  
  tab <- merge(int, slope)
  if (i == 1) {
    tabis <- copy(tab)
  } else {
    tabis <- rbind(tabis, tab, use.names = F)
  }
  i <- i + 1
}
setnames(tabis, "get", "Demographic")
tabis[, c("m1", "m2") := NULL]
caltab <- merge(caltab, tabis)

#Observed/Expected 
imd<-c("imd_cat")

i <- 1
for (x in imd){
  oe <- colofit[, {
    sf <- survfit(Surv(time = fu_days, event = crc_1y) ~ 1, data = .SD, id = id)
    .(obs = 1 - summary(sf, time = 365)$surv,
      se  = summary(sf, time = 365)$std.err,
      exp = mean(colofit_surv_predict))
  },
  keyby = get(x)
  ]
  oe[, oe := obs/exp]
  oe[, se_oe := se/exp]
  oe[, oe.lci := oe - (1.96*se_oe)]
  oe[, oe.uci := oe + (1.96*se_oe)]
  #table building
  if (i == 1) {
    taboe <- copy(oe)
  } else {
    taboe <- rbind(taboe, oe)
  }
  i <- i + 1
}
setnames(taboe, "get", "Demographic")
caltab <- merge(caltab, taboe) #keep taboe if need obs or expected again
caltab[, c("obs", "se", "exp", "se_oe") := NULL]
calib.tte[, exp.int:=exp(intercept)]
caltab[, exp.int := exp(intercept)] #can approximate CIs by exp the int.lci and int.uci later if required
setnames(caltab, "c_stat", "cstat")
caltab <- rbind(caltab1, caltab)
caltab[2, 1:="Male"]
caltab[3, 1:="Female"]


#save discrimination and calibration table
print(xtable(caltab, digits = 4),
      type = "html",
      file = ("tables/colofit_calib_demographics.html"),
      include.rownames = F)

##Harrell's C Plot ----
demographics<-c("sex", "agecat", "year", "imd_cat") #add eth


n <- as.data.table(colofit[, .N])
n[, Demographic := "Overall"]
setnames(n, "V1", "N")
setcolorder(n, c("Demographic", "N"))
for (x in demographics){
  n2 <- colofit[, .N, keyby = get(x)]
  n <- rbind(n, n2, use.names = F)
}
n<-n[,2]

caltab_n<-cbind(caltab, n)

blank <- caltab_n[0][1]
blank[, Demographic := " "]

caltabn <- rbind( #needs editing no of line
  caltab_n[1],
  blank,
  caltab_n[2:3],
  blank,
  caltab_n[4:8],
  blank,
  caltab_n[9:13],
  blank,
  caltab_n[14:18],
  blank,
  caltab_n[19:21])
caltabn[2, Demographic := "Sex"]
caltabn[5, Demographic := "Age group (years)"]
caltabn[11, Demographic := "Year of FIT"]
caltabn[17, Demographic := "Index of Multiple Deprivation (IMD)"]
caltabn<-caltabn[1:22,] #add eth

ggplot(caltabn, aes(
  x = cstat,
  y = factor(Demographic, levels = rev(unique(Demographic))))) +
  geom_point(aes(size = N), shape = 16, colour = "blue", na.rm = T) +
  geom_errorbar(aes(xmin = cs.lci, xmax = cs.uci), height = 0.1, size = 0.4, na.rm = T) +
  geom_vline(xintercept = 0.5, linetype = "dashed", colour = "grey50") +
  scale_x_continuous(limits = c(0.5, 1), expand = c(0, 0)) +
  scale_size_continuous(range = c(0.4, 2), guide = "none") +  # adjust min/max circle size
  labs(
    x = "Harrell's C",
    y = NULL
  ) +
  theme_bw() +
  theme(
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(size = 8),
    axis.text.x = element_text(size = 8),
    axis.title.x = element_text(size = 8)
  )

ggsave(last_plot(), file = "plots/c_statistic_by_demographics.tiff")

## CITL Intercept Plot ----
ggplot(caltabn, aes(
  x = intercept,
  y = factor(Demographic, levels = rev(unique(Demographic))))) +
  geom_point(aes(size = N), shape = 16, colour = "blue", na.rm = T) +
  geom_errorbar(aes(xmin = int.lci, xmax = int.uci), height = 0.1, size = 0.4, na.rm = T) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
  scale_x_continuous(limits = c(-0.2, 0.6), expand = c(0, 0)) +
  scale_size_continuous(range = c(0.4, 2), guide = "none") +  # adjust min/max circle size
  labs(
    x = "CITL (intercept)",
    y = NULL
  ) +
  theme_bw() +
  theme(
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(size = 8),
    axis.text.x = element_text(size = 8),
    axis.title.x = element_text(size = 8)
  )

ggsave(last_plot(), file = "plots/CITL_Intercept_by_demographics.tiff")

## Calibration Slope Plot ----
ggplot(caltabn, aes(
  x = slope,
  y = factor(Demographic, levels = rev(unique(Demographic))))) +
  geom_point(aes(size = N), shape = 16, colour = "blue", na.rm = T) +
  geom_errorbar(aes(xmin = slo.lci, xmax = slo.uci), height = 0.1, size = 0.4, na.rm = T) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +
  scale_x_continuous(limits = c(0.6, 1.2), expand = c(0, 0),
                     breaks = c(0.8, 1.0, 1.2, 1.4, 1.6)) +
  scale_size_continuous(range = c(0.4, 2), guide = "none") +  # adjust min/max circle size
  labs(
    x = "Calibration slope",
    y = NULL
  ) +
  theme_bw() +
  theme(
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(size = 8),
    axis.text.x = element_text(size = 8),
    axis.title.x = element_text(size = 8)
  )

ggsave(last_plot(), file = "plots/Calibration_Slope_by_demographics.tiff")

##Observed/Expected Slope Plot ----
ggplot(caltabn, aes(x = oe,
                    y = factor(Demographic, levels = rev(unique(Demographic))))) +
  geom_point(aes(size = N), shape = 16, colour = "blue", na.rm = T) +
  geom_errorbar(aes(xmin = oe.lci, xmax = oe.uci), height = 0.1, size = 0.4, na.rm = T) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +
  scale_x_continuous(limits = c(0.9, 1.8), expand = c(0, 0),
                     breaks = seq(0, 2, by = 0.2)) +
  scale_size_continuous(range = c(0.4, 2), guide = "none") +  # adjust min/max circle size
  labs(
    x = "Observed/Expected Ratio",
    y = NULL
  ) +
  theme_bw() +
  theme(
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(size = 8),
    axis.text.x = element_text(size = 8),
    axis.title.x = element_text(size = 8)
  )

ggsave(last_plot(), file = "plots/Obesrved_Expected_by_demographics.tiff")

remove(blank, cal_table, calib, calib.tte, caltab, caltab_n, caltab1, caltabn, cs_tab, cstat,
       int, m1, m2, m3, n, n2, oe, pred, slope, tab, tabis, taboe, temp)

