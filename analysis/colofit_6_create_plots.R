# COLOFIT: Calibration plots ----

library(data.table)
library(ggplot2)
dir.create("output/cf6", recursive = TRUE, showWarnings = FALSE)

combined <- readRDS(
  "output/cf5/cf5_combined_table.rds"
)

# Create a copy so the combined table remains unchanged
# Prepare plotting data ----
plot_data <- copy(combined)

# Add section headings
plot_data[, Section := fcase(
  Demographic == "Overall", "Overall",
  Demographic == "year", "Year of FIT",
  Demographic == "sex", "Sex",
  Demographic == "agecat", "Age group (years)",
  Demographic == "eth", "Ethnicity",
  Demographic == "imd", "Index of Multiple Deprivation (IMD)",
  Demographic == "reg", "Region",
  default = as.character(Demographic)
)]

# Create display labels
plot_data[, Label := fifelse(
  Demographic == "Overall",
  "Overall",
  paste0("   ", Category)
)]

# Define demographic order
demographic_order <- c(
  "Overall", "year", "sex", "agecat",
  "eth", "imd", "reg"
)

plot_data[, Demographic := factor(
  Demographic,
  levels = demographic_order
)]

setorder(plot_data, Demographic, Category)

# Create section heading rows (excluding Overall)
headings <- unique(
  plot_data[Demographic != "Overall", .(Demographic, Section)]
)

# Add missing values to heading rows
headings[, `:=`(
  Category = NA_character_,
  Label = Section,
  N = NA_real_,
  cstat = NA_real_,
  cs.lci = NA_real_,
  cs.uci = NA_real_,
  intercept = NA_real_,
  int.lci = NA_real_,
  int.uci = NA_real_,
  slope = NA_real_,
  slo.lci = NA_real_,
  slo.uci = NA_real_,
  obs = NA_real_,
  se = NA_real_,
  exp = NA_real_,
  exp.int = NA_real_,
  oe = NA_real_,
  oe.lci = NA_real_,
  oe.uci = NA_real_
)]

# Combine headings and actual results
plot_data <- rbindlist(
  list(
    headings,
    plot_data[, .(
      Demographic,
      Category,
      Label,
      N,
      cstat, cs.lci, cs.uci,
      intercept, int.lci, int.uci,
      slope, slo.lci, slo.uci,
      obs, se, exp, exp.int,
      oe, oe.lci, oe.uci
    )]
  ),
  fill = TRUE
)

# Identify heading rows
plot_data[, heading_order := fifelse(
  is.na(Category), 0L, 1L
)]

# Sort headings before their categories
setorder(plot_data, Demographic, heading_order, Category)

# Reverse order for ggplot's vertical axis
plot_data[, Label := factor(
  Label,
  levels = rev(unique(Label))
)]


# C-statistic plot ----
p_cstat <- ggplot(plot_data, aes(x = cstat, y = Label)) +
  geom_point(
    aes(size = N),
    shape = 16,
    colour = "blue",
    na.rm = TRUE
  ) +
  geom_errorbar(
    aes(
      xmin = cs.lci,
      xmax = cs.uci
    ),
    height = 0.1,
    linewidth = 0.4,
    na.rm = TRUE
  ) +
  geom_vline(
    xintercept = 0.5,
    linetype = "dashed",
    colour = "grey50"
  ) +
  scale_x_continuous(
    limits = c(0.5, 1),
    expand = c(0, 0)
  ) +
  scale_size_continuous(
    range = c(0.5, 2.5),
    guide = "none"
  ) +
  labs(
    x = "Harrell's C-statistic",
    y = NULL
  ) +
  theme_bw() +
  theme(
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(size = 8),
    axis.text.x = element_text(size = 8),
    axis.title.x = element_text(size = 9)
  )
p_cstat
ggsave(
  filename = "output/cf6/cf6_c_statistic_by_demographics.png",
  plot = p_cstat,
  width = 8,
  height = 7,
  dpi = 300,
)

# CITL Intercept Plot ----
p_intercept <- ggplot(plot_data, aes(x = intercept, y = Label)) +
  geom_point(
    aes(size = N),
    shape = 16,
    colour = "blue",
    na.rm = TRUE
  ) +
  geom_errorbar(
    aes(
      xmin = int.lci,
      xmax = int.uci
    ),
    height = 0.1,
    linewidth = 0.4,
    na.rm = TRUE
  ) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    colour = "grey50"
  ) +
  scale_x_continuous(
    limits = c(-0.2, 0.6),
    expand = c(0, 0)
  ) +
  scale_size_continuous(
    range = c(0.5, 2.5),
    guide = "none"
  ) +
  labs(
    x = "CITL (intercept)",
    y = NULL
  ) +
  theme_bw() +
  theme(
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(size = 8),
    axis.text.x = element_text(size = 8),
    axis.title.x = element_text(size = 9)
  )
p_intercept
ggsave(
  filename = "output/cf6/cf6_citl_intercept_by_demographics.png",
  plot = p_intercept,
  width = 8,
  height = 7,
  dpi = 300,
)

# Calibration Slope Plot ----
p_slope <- ggplot(plot_data, aes(x = slope, y = Label)) +
  geom_point(
    aes(size = N),
    shape = 16,
    colour = "blue",
    na.rm = TRUE
  ) +
  geom_errorbar(
    aes(
      xmin = slo.lci,
      xmax = slo.uci
    ),
    height = 0.1,
    linewidth = 0.4,
    na.rm = TRUE
  ) +
  geom_vline(
    xintercept = 1,
    linetype = "dashed",
    colour = "grey50"
  ) +
  scale_x_continuous(
    limits = c(0.6, 1.2),
    expand = c(0, 0),
    breaks = c(0.6, 0.8, 1.0, 1.2, 1.4, 1.6)
  ) +
  scale_size_continuous(
    range = c(0.5, 2.5),
    guide = "none"
  ) +
  labs(
    x = "Calibration slope",
    y = NULL
  ) +
  theme_bw() +
  theme(
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(size = 8),
    axis.text.x = element_text(size = 8),
    axis.title.x = element_text(size = 9)
  )
p_slope
ggsave(
  filename = "output/cf6/cf6_calibration_slope_by_demographics.png",
  plot = p_slope,
  width = 8,
  height = 7,
  dpi = 300,
)


# Observed/Expected Ratio ----
p_oe <- ggplot(plot_data, aes(x = oe, y = Label)) +
  geom_point(
    aes(size = N),
    shape = 16,
    colour = "blue",
    na.rm = TRUE
  ) +
  geom_errorbar(
    aes(xmin = oe.lci, xmax = oe.uci),
    height = 0.1,
    linewidth = 0.4,
    na.rm = TRUE
  ) +
  geom_vline(
    xintercept = 1,
    linetype = "dashed",
    colour = "grey50"
  ) +
  scale_x_continuous(
    limits = c(0.9, 1.8),
    expand = c(0, 0),
    breaks = seq(0, 2, by = 0.2)
  ) +
  scale_size_continuous(
    range = c(0.5, 2.5),
    guide = "none"
  ) +
  labs(
    x = "Observed/Expected Ratio",
    y = NULL
  ) +
  theme_bw() +
  theme(
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(size = 8),
    axis.text.x = element_text(size = 8),
    axis.title.x = element_text(size = 9)
  )
p_oe
ggsave(
  filename = "output/cf6/cf6_observed_expected_by_demographics.png",
  plot = p_oe,
  width = 8,
  height = 7,
  dpi = 300,
)

# Check limits ----
plot_ranges <- rbindlist(list(
  # Harrell's C-statistic
  plot_data[
    !is.na(cstat),
    .(
      Metric = "Harrell's C",
      min_estimate = min(cstat),
      max_estimate = max(cstat),
      min_CI = min(cs.lci, na.rm = TRUE),
      max_CI = max(cs.uci, na.rm = TRUE)
    )
  ],
  # Calibration intercept (CITL)
  plot_data[
    !is.na(intercept),
    .(
      Metric = "CITL intercept",
      min_estimate = min(intercept),
      max_estimate = max(intercept),
      min_CI = min(int.lci, na.rm = TRUE),
      max_CI = max(int.uci, na.rm = TRUE)
    )
  ],
  # Calibration slope
  plot_data[
    !is.na(slope),
    .(
      Metric = "Calibration slope",
      min_estimate = min(slope),
      max_estimate = max(slope),
      min_CI = min(slo.lci, na.rm = TRUE),
      max_CI = max(slo.uci, na.rm = TRUE)
    )
  ],
  # Observed/Expected ratio
  plot_data[
    !is.na(oe),
    .(
      Metric = "Observed/Expected ratio",
      min_estimate = min(oe),
      max_estimate = max(oe),
      min_CI = min(oe.lci, na.rm = TRUE),
      max_CI = max(oe.uci, na.rm = TRUE)
    )
  ]
  
), fill = TRUE)
print(plot_ranges)

# Harrell's C: 10 widest CIs
plot_data[
  !is.na(cs.lci) & !is.na(cs.uci),
  .(Demographic, Category, N, Estimate = cstat,
    Lower_CI = cs.lci, Upper_CI = cs.uci,
    CI_width = cs.uci - cs.lci)
][order(-CI_width)][1:10]

# Calibration slope: 10 widest CIs
plot_data[
  !is.na(slo.lci) & !is.na(slo.uci),
  .(Demographic, Category, N, Estimate = slope,
    Lower_CI = slo.lci, Upper_CI = slo.uci,
    CI_width = slo.uci - slo.lci)
][order(-CI_width)][1:10]

# CITL intercept: 10 widest CIs
plot_data[
  !is.na(int.lci) & !is.na(int.uci),
  .(Demographic, Category, N, Estimate = intercept,
    Lower_CI = int.lci, Upper_CI = int.uci,
    CI_width = int.uci - int.lci)
][order(-CI_width)][1:10]

# O/E ratio: 10 widest CIs
plot_data[
  !is.na(oe.lci) & !is.na(oe.uci),
  .(Demographic, Category, N, Estimate = oe,
    Lower_CI = oe.lci, Upper_CI = oe.uci,
    CI_width = oe.uci - oe.lci)
][order(-CI_width)][1:10]

# Harrell's C
cat("Harrell's C range\n")
range(
  c(plot_data$cstat, plot_data$cs.lci, plot_data$cs.uci),
  na.rm = TRUE
)

# Calibration intercept
cat("Calibration intercept range\n")
range(
  c(plot_data$intercept, plot_data$int.lci, plot_data$int.uci),
  na.rm = TRUE
)

# Calibration slope
cat("Calibration slope range\n")
range(
  c(plot_data$slope, plot_data$slo.lci, plot_data$slo.uci),
  na.rm = TRUE
)

# Observed/Expected
cat("Observed/Expected range\n")
range(
  c(plot_data$oe, plot_data$oe.lci, plot_data$oe.uci),
  na.rm = TRUE
)