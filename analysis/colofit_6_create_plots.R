# COLOFIT: Calibration plots ----

library(data.table)
library(ggplot2)

caltab <- readRDS(
  "output/cf2/cf2_calibration_demographics.rds"
)

# C-statistic plot
p_cstat <- ggplot(
  caltab,
  aes(x = cstat, y = Category)
) +
  geom_point(na.rm = TRUE) +
  geom_errorbar(
    aes(xmin = cs.lci, xmax = cs.uci),
    width = 0.1,
    na.rm = TRUE
  ) +
  geom_vline(xintercept = 0.5, linetype = "dashed") +
  facet_wrap(~Demographic, scales = "free_y") +
  labs(x = "Harrell's C", y = NULL) +
  theme_bw()

ggsave(
  "output/cf2/cf2_c_statistic_by_demographics.tiff",
  p_cstat,
  width = 9,
  height = 7,
  dpi = 300
)


# Calibration intercept plot
p_intercept <- ggplot(
  caltab,
  aes(x = intercept, y = Category)
) +
  geom_point(na.rm = TRUE) +
  geom_errorbar(
    aes(xmin = int.lci, xmax = int.uci),
    width = 0.1,
    na.rm = TRUE
  ) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  facet_wrap(~Demographic, scales = "free_y") +
  labs(x = "Calibration intercept", y = NULL) +
  theme_bw()

ggsave(
  "output/cf2/cf2_CITL_intercept_by_demographics.tiff",
  p_intercept,
  width = 9,
  height = 7,
  dpi = 300
)


# Calibration slope plot
p_slope <- ggplot(
  caltab,
  aes(x = slope, y = Category)
) +
  geom_point(na.rm = TRUE) +
  geom_errorbar(
    aes(xmin = slo.lci, xmax = slo.uci),
    width = 0.1,
    na.rm = TRUE
  ) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  facet_wrap(~Demographic, scales = "free_y") +
  labs(x = "Calibration slope", y = NULL) +
  theme_bw()

ggsave(
  "output/cf2/cf2_calibration_slope_by_demographics.tiff",
  p_slope,
  width = 9,
  height = 7,
  dpi = 300
)


# Observed/Expected plot
p_oe <- ggplot(
  caltab,
  aes(x = oe, y = Category)
) +
  geom_point(na.rm = TRUE) +
  geom_errorbar(
    aes(xmin = oe.lci, xmax = oe.uci),
    width = 0.1,
    na.rm = TRUE
  ) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  facet_wrap(~Demographic, scales = "free_y") +
  labs(x = "Observed/Expected ratio", y = NULL) +
  theme_bw()

ggsave(
  "output/cf2/cf2_observed_expected_by_demographics.tiff",
  p_oe,
  width = 9,
  height = 7,
  dpi = 300
)