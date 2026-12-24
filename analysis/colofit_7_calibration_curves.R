#COLOFIT -----

# Final calibration curves, using all datapoints----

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
library(grid)
library(graphics)
dir.create("output/cf7", recursive = TRUE, showWarnings = FALSE)

# Import data ----
colofit <-readRDS("output/colofit_filtered.rds")
colofit<-as.data.table(colofit)

# Apply the algorithm ----
colofit[, bz := -0.6592014]
colofit[,a := 1.6685765*(age/100)^3 -13.9435406*(age/100)^3 * log(age/100)]
colofit[,f := -1.9965475*(fit_value/100)^(-0.5) - 0.2657153*(fit_value/100)^(-0.5)*log(fit_value/100)]
colofit[,p :=  0.9208493 *log(plt/100)]
colofit[,m := -3.9007829 * (mcv/100)]
colofit[,s := 0.4543275 *(sex == 1)]
colofit[,lp := a+f+p+m+s]
colofit[,colofit_surv_predict := 1 - exp(bz)^exp(a+f+p+m+s)]

# Check required variables
colofit[, .(
  N = .N,
  missing_lp = sum(is.na(lp)),
  missing_prediction = sum(is.na(colofit_surv_predict)),
  missing_followup = sum(is.na(fu_days)),
  missing_outcome = sum(is.na(crc_1y)),
  missing_id = sum(is.na(id))
)]

# Check predicted risks
summary(colofit$colofit_surv_predict)

# Check prediction range
range(colofit$colofit_surv_predict, na.rm = TRUE)

# Check follow-up
summary(colofit$fu_days)

calmodel <- rms::cph(Surv(fu_days, crc_1y) ~ lp,
                     data = colofit,
                     x = TRUE, y = TRUE, surv = TRUE)
calrcsmodel <- rms::cph(Surv(fu_days, crc_1y) ~ rms::rcs(lp,5),
                        data = colofit,
                        x = TRUE, y = TRUE, surv = TRUE)

obs_caldata <- rms::survest(calmodel, times = 365.25, newdata = colofit)
caldata <- data.table("Observed" = 1-obs_caldata $surv,
                      "Lower" = 1-obs_caldata$upper,
                      "Upper" = 1-obs_caldata$lower,
                      "Predicted" = colofit$colofit_surv_predict)

obs_calrcsdata <- rms::survest(calrcsmodel, times = 365.25, newdata = colofit)

calrcsdata <- data.table("Observed" = 1- obs_calrcsdata$surv,
                         "Lower" =  1- obs_calrcsdata$upper,
                         "Upper" =  1- obs_calrcsdata$lower,
                         "Predicted" = colofit$colofit_surv_predict,
                         key = "Predicted")

nrow(caldata)
nrow(calrcsdata)
nrow(colofit)

# Numerical measures
absdiff_cph <- abs(caldata$Predicted - caldata$Observed)
stats <- list()
stats$Calibration$Statistics <- c(
  "ICI" = mean(absdiff_cph),
  setNames(quantile(absdiff_cph, c(0.5, 0.9)), c("E50", "E90")),
  "Emax" = max(absdiff_cph)
)

# Calibration slope (fixed time point)
stats$Calibration$Slope <- c(
  "calibration slope" = unname(calmodel$coef),
  "2.5 %"  = calmodel$coef - qnorm(1 - 0.05 / 2) * sqrt(calmodel$var),
  "97.5 %" = calmodel$coef + qnorm(1 - 0.05 / 2) * sqrt(calmodel$var)
)

# Overall performance
bin_breaks <- seq(0, 1, length.out = 1001)
bins_axis <- -0.1
bin_midpoints <- (bin_breaks[-1] + bin_breaks[-length(bin_breaks)]) / 2

f0_obs <- caldata[
  colofit$crc_1y == 0 &
    colofit$colofit_surv_predict != 1 &
    colofit$colofit_surv_predict != 0,
  .N,
  by = .(bin = findInterval(Observed, bin_breaks, rightmost.closed = TRUE))
][
  bin > 0 & bin < length(bin_breaks)
][
  , `:=`(
    bins = bin_midpoints[bin],
    x = bins_axis,
    xend = bins_axis - 0.085 * N / max(N)
  )
]


f1_obs <- caldata[
  colofit$crc_1y == 1 &
    colofit$colofit_surv_predict != 1 &
    colofit$colofit_surv_predict != 0,
  .N,
  by = .(bin = findInterval(Observed, bin_breaks, rightmost.closed = TRUE))
][
  bin > 0 & bin < length(bin_breaks)
][
  , `:=`(
    bins = bin_midpoints[bin],
    x = bins_axis,
    xend = bins_axis + 0.085 * N / max(N)
  )
]



f0_pred <- caldata[colofit$crc_1y == 0 &
                     colofit$colofit_surv_predict != 1 &
                     colofit$colofit_surv_predict != 0,
                   .N,
                   by = .(bin = findInterval(Predicted, bin_breaks, rightmost.closed = TRUE))
][
  bin > 0 & bin < length(bin_breaks)
][
  , `:=`(
    bins = bin_midpoints[bin],
    y = bins_axis,
    yend = bins_axis - 0.085 * N / max(N)
  )
]


f1_pred <- caldata[colofit$crc_1y == 1 &
                     colofit$colofit_surv_predict != 1 &
                     colofit$colofit_surv_predict != 0,
                   .N,
                   by = .(bin = findInterval(Predicted, bin_breaks, rightmost.closed = TRUE))
][
  bin > 0 & bin < length(bin_breaks)
][
  , `:=`(
    bins = bin_midpoints[bin],
    y = bins_axis,
    yend = bins_axis + 0.085 * N / max(N)
  )
]

xlim = c(-0.15,1.05)
ylim = c(-0.2,1.1)
col.ideal = 'black'
col.cox = 'black'
fill.cox = 'darkgrey'
col.rcs = 'blue'
fill.rcs = 'lightblue'
legCol = c("Ideal" = col.ideal,
           "Cox Calibration" = col.cox,
           "Calibration Curve" = col.rcs)

##Create calibration plot
calicurve<-ggplot2::ggplot() +
  ggplot2::geom_ribbon(ggplot2::aes(x=Predicted,ymin=Lower,ymax=Upper), fill = fill.rcs, 
                       colour = "blue", linetype = "dashed", linewidth = 0.2, data = calrcsdata, alpha = 0.3) +
  ggplot2::geom_line(ggplot2::aes(x=x,y=y, colour = "Ideal"), data = data.frame(x = 0:1,y=0:1), linewidth = 0.5, 
                     linetype = "dashed",show.legend = T) +
  ggplot2::geom_line(ggplot2::aes(x=Predicted,y=Observed, colour = "Calibration Curve"), data = calrcsdata) +
  ggplot2::geom_segment(data = f1_pred,
                        ggplot2::aes(x=bins,y=y,xend=bins,yend=yend)) +
  ggplot2::geom_segment(data = f0_pred,
                        ggplot2::aes(x=bins,y=y,xend=bins,yend=yend)) +
  ggplot2::geom_line(data = data.frame(x = c(min(f0_pred$bins,f1_pred$bins)-0.01,
                                             max(f0_pred$bins,f1_pred$bins)+0.01),
                                       y = c(bins_axis,bins_axis)),
                     ggplot2::aes(x=x,y=y)) +
  ggplot2::annotate(geom = "text", x = max(f0_pred$bins,f1_pred$bins) - 0.1, y = bins_axis + 0.04, label = "CRC", size = 3) +
  ggplot2::annotate(geom = "text", x = max(f0_pred$bins,f1_pred$bins) - 0.1, y = bins_axis - 0.04, label = "No CRC", size = 3) +
  ggplot2::geom_segment(data = f1_obs,
                        ggplot2::aes(x=x,y=bins,xend=xend,yend=bins)) +
  ggplot2::geom_segment(data = f0_obs,
                        ggplot2::aes(x=x,y=bins,xend=xend,yend=bins)) +
  ggplot2::geom_line(data = data.frame(x = c(bins_axis,bins_axis),
                                       y = c(min(f0_obs$bins,f1_obs$bins)-0.01,
                                             max(f0_obs$bins,f1_obs$bins)+0.01)),
                     ggplot2::aes(x=x,y=y)) +
  ggplot2::annotate(geom = "text", x = bins_axis + 0.04, y = max(f0_obs$bins,f1_obs$bins) - 0.1, label = "CRC", size = 3, angle = 90) +
  ggplot2::annotate(geom = "text", x = bins_axis - 0.04, y = max(f0_obs$bins,f1_obs$bins) - 0.1, label = "No CRC", size = 3, angle = 90) +
  ggplot2::annotate(geom = "text", x = bins_axis, y = bins_axis, label = "Freq.\n densities", size = 2.5) +
  
  ggplot2::labs(x = "Predicted Risk", y = "Observed Risk") +
  ggplot2::scale_colour_manual("",values = legCol, breaks = names(legCol)) +
  ggplot2::guides(colour =
                    ggplot2::guide_legend(override.aes =
                                            list(linetype = c(2,1),
                                                 shape = c(NA,NA),
                                                 linewidth = c(0.5,0.5),
                                                 size = 7))) +
  ggplot2::theme_bw() + ggplot2::theme(
    panel.border = ggplot2::element_rect(colour = "black", fill = NA, linewidth = 1),
    
    axis.text = ggplot2::element_text(size = 12),
    axis.title = ggplot2::element_text(size = 14),
    plot.margin = ggplot2::margin(11,11,5.5,5.5,"points"),
    legend.position = 'bottom',
    legend.box.spacing = unit(0, "pt"),
    legend.margin = margin(t = 0)) +
  ggplot2::coord_cartesian(xlim,ylim) +
  scale_x_continuous(breaks = seq(0, 1, by = 0.25)) +
  scale_y_continuous(breaks = seq(0, 1, by = 0.25)) +
  coord_equal()

calicurve
ggsave(
  filename = "output/cf7/cf7_calibration_plot_cc_predbins_freq.png",
  plot = calicurve,
  width = 10,
  height = 6,
  dpi = 300
)


#now the same but at up to 10% risk only
calicurve2<-ggplot2::ggplot() +
  #ggplot2::geom_ribbon(ggplot2::aes(x=Predicted,ymin=Lower,ymax=Upper), fill = fill.cox, data = caldata, alpha = 0.3) +
  ggplot2::geom_ribbon(ggplot2::aes(x=Predicted,ymin=Lower,ymax=Upper), fill = fill.rcs, data = calrcsdata, alpha = 0.3) +
  ggplot2::geom_line(ggplot2::aes(x=x,y=y, colour = "Ideal"), data = data.frame(x = 0:1,y=0:1), linewidth = 0.5, 
                     linetype = "dashed",show.legend = T) +
  #ggplot2::geom_line(ggplot2::aes(x=Predicted,y=Observed, colour = "Cox Calibration"),linetype = 'dashed', data = caldata) +
  ggplot2::geom_line(ggplot2::aes(x=Predicted,y=Observed, colour = "Calibration Curve"), data = calrcsdata) +
  ggplot2::geom_segment(data = f1_pred,
                        ggplot2::aes(x=bins,y=y,xend=bins,yend=yend)) +
  ggplot2::geom_segment(data = f0_pred,
                        ggplot2::aes(x=bins,y=y,xend=bins,yend=yend)) +
  ggplot2::geom_line(data = data.frame(x = c(min(f0_pred$bins,f1_pred$bins)-0.01,
                                             max(f0_pred$bins,f1_pred$bins)+0.01),
                                       y = c(bins_axis,bins_axis)),
                     ggplot2::aes(x=x,y=y)) +
  ggplot2::annotate(geom = "text", x = max(f0_pred$bins,f1_pred$bins), y = bins_axis + 0.04, label = "CRC", size = 3) +
  ggplot2::annotate(geom = "text", x = max(f0_pred$bins,f1_pred$bins), y = bins_axis - 0.04, label = "No CRC", size = 3) +
  ggplot2::geom_segment(data = f1_obs,
                        ggplot2::aes(x=x,y=bins,xend=xend,yend=bins)) +
  ggplot2::geom_segment(data = f0_obs,
                        ggplot2::aes(x=x,y=bins,xend=xend,yend=bins)) +
  ggplot2::geom_line(data = data.frame(x = c(bins_axis,bins_axis),
                                       y = c(min(f0_obs$bins,f1_obs$bins)-0.01,
                                             max(f0_obs$bins,f1_obs$bins)+0.01)),
                     ggplot2::aes(x=x,y=y)) +
  ggplot2::annotate(geom = "text", x = bins_axis + 0.02, y = max(f0_obs$bins,f1_obs$bins), label = "CRC", size = 3, angle = 90) +
  ggplot2::annotate(geom = "text", x = bins_axis - 0.02, y = max(f0_obs$bins,f1_obs$bins), label = "No CRC", size = 3, angle = 90) +
  ggplot2::annotate(geom = "text", x = bins_axis, y = bins_axis, label = "Frequency\n densities", size = 3) +
  # ggplot2::annotate(geom = "text",
  # 									x = max(f0_obs$bins,f1_obs$bins)+ 0.1,
  # 									y = max(f0_obs$bins,f1_obs$bins),
  # 									label = paste0("Slope: ",
  # 																 round(stats$Calibration$Slope[1],2),
  # 																 "\n(",round(stats$Calibration$Slope[2],2)," to ",round(stats$Calibration$Slope[3],2),")"),
  # 									size = 4) +
  ggplot2::labs(x = "Predicted Risk", y = "Observed Risk") +
  ggplot2::scale_colour_manual("",values = legCol, breaks = names(legCol)) +
  ggplot2::guides(colour =
                    ggplot2::guide_legend(override.aes =
                                            list(linetype = c(2,1),
                                                 shape = c(NA,NA),
                                                 linewidth = c(0.5,0.5),
                                                 size = 7))) +
  ggplot2::theme_bw() + ggplot2::theme(#plot.background = ggplot2::element_blank(),
    panel.border = ggplot2::element_rect(colour = "black", fill = NA, linewidth = 1),
    #panel.grid.major = ggplot2::element_blank(),
    #panel.grid.minor = ggplot2::element_blank(),
    axis.text = ggplot2::element_text(size = 12),
    axis.title = ggplot2::element_text(size = 14),
    plot.margin = ggplot2::margin(11,11,5.5,5.5,"points"),
    legend.position = 'bottom',
    legend.box.spacing = unit(0, "pt"),
    legend.margin = margin(t = 0)) +
  ggplot2::coord_cartesian(c(0, 0.1), c(0, 0.1)) +
  scale_x_continuous(breaks = seq(0, 1, by = 0.02)) +
  scale_y_continuous(breaks = seq(0, 1, by = 0.02))
calicurve2
ggsave(
  filename = "output/cf7/cf7_calib_curve_cc_predbins_0.1risk_zoomed.png",
  plot = calicurve2,
  width = 10,
  height = 6,
  dpi = 300
)
