project_dir <- "c:/Users/debru/OneDrive - University of Southern California/2026 - Synth Contol Project"
setwd(project_dir)

local_lib <- file.path(project_dir, "_local_r_libs")
if (!dir.exists(local_lib)) {
  dir.create(local_lib, recursive = TRUE)
}
.libPaths(c(local_lib, .libPaths()))

required_pkgs <- c("ggplot2", "rlang", "GGally", "patchwork")
missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)]

if (length(missing_pkgs) > 0) {
  install.packages(missing_pkgs, lib = local_lib, repos = "https://cloud.r-project.org")
}

library(ggplot2)
library(patchwork)
source("R/bdb-plots.R")

set.seed(42)

demo_dir <- file.path(getwd(), "demo_outputs")
if (!dir.exists(demo_dir)) {
  dir.create(demo_dir, recursive = TRUE)
}

# 1. Histogram
hist_data <- data.frame(
  value = c(rnorm(180, mean = 50, sd = 8), rnorm(60, mean = 68, sd = 5))
)

p_hist <- bdb_plot(
  hist_data,
  "hist",
  x = value,
  title = "BDB Demo: Histogram",
  x_label = "Observed Value"
)

# 2. Grouped histogram
hist_grouped_data <- data.frame(
  value = c(rnorm(120, 50, 8), rnorm(120, 58, 7)),
  grp = rep(c("Control", "Treated"), each = 120)
)

p_hist_grouped <- bdb_plot(
  hist_grouped_data,
  "hist",
  x = value,
  group = grp,
  bins = 24,
  title = "BDB Demo: Grouped Histogram",
  x_label = "Observed Value"
)

# 3. Simple bar chart
bar_data <- data.frame(
  category = c("Baseline", "Pilot", "Fielded", "Sustainment"),
  total = c(14.2, 18.9, 16.8, 20.4)
)

p_bar <- bdb_plot(
  bar_data,
  "bar",
  x = category,
  y = total,
  title = "BDB Demo: Simple Bar Chart",
  y_label = "Composite Score"
)

# 4. Grouped columns
grouped_data <- data.frame(
  year = rep(c("FY22", "FY23", "FY24"), each = 3),
  amount = c(18, 11, 6, 20, 13, 8, 17, 15, 9),
  segment = rep(c("Operations", "R&D", "Training"), times = 3)
)

p_grouped <- bdb_plot(
  grouped_data,
  "grouped",
  x = year,
  y = amount,
  group = segment,
  title = "BDB Demo: Grouped Columns",
  y_label = "Budget"
)

# 5. Stacked bars
p_stacked <- bdb_plot(
  grouped_data,
  "stacked",
  x = year,
  y = amount,
  group = segment,
  title = "BDB Demo: Stacked Bar Chart",
  y_label = "Budget"
)

# 6. Column chart
col_data <- data.frame(
  milestone = c("Design", "Build", "Test", "Deploy"),
  score = c(72, 81, 77, 85)
)

p_col <- bdb_plot(
  col_data,
  "col",
  x = milestone,
  y = score,
  title = "BDB Demo: Column Chart",
  y_label = "Readiness Score"
)

# 7. Scatter
scatter_data <- data.frame(
  readiness = c(62, 68, 71, 75, 80, 84, 88, 91),
  performance = c(58, 61, 67, 70, 73, 79, 83, 87),
  phase = c("Pre", "Pre", "Pre", "Transition", "Transition", "Post", "Post", "Post")
)

p_scatter <- bdb_plot(
  scatter_data,
  "scatter",
  x = readiness,
  y = performance,
  group = phase,
  title = "BDB Demo: Scatter Plot"
)

# 8. Scatter with regression
scatter_reg_data <- data.frame(
  investment = seq(10, 100, length.out = 25),
  output = 15 + 0.65 * seq(10, 100, length.out = 25) + rnorm(25, sd = 6)
)

p_scatter_reg <- bdb_plot(
  scatter_reg_data,
  "scatter-reg",
  x = investment,
  y = output,
  title = "BDB Demo: Scatter With Regression",
  x_label = "Investment",
  y_label = "Output"
)

# 9. Area chart
area_data <- data.frame(
  year = 2017:2025,
  volume = c(18, 21, 25, 23, 28, 32, 30, 35, 38)
)

p_area <- bdb_plot(
  area_data,
  "area",
  x = year,
  y = volume,
  title = "BDB Demo: Area Chart",
  y_label = "Volume"
)

# 10. Box-and-whiskers
box_data <- data.frame(
  cohort = rep(c("Control", "Pilot", "Fielded"), each = 25),
  outcome = c(
    rnorm(25, mean = 52, sd = 6),
    rnorm(25, mean = 59, sd = 5),
    rnorm(25, mean = 64, sd = 4)
  )
)

p_box <- bdb_plot(
  box_data,
  "box-whiskers",
  x = cohort,
  y = outcome,
  title = "BDB Demo: Box-and-Whisker Plot",
  y_label = "Outcome"
)

# 11. Line with confidence interval
line_data <- data.frame(
  year = 2018:2025,
  outcome = c(9.8, 10.1, 10.6, 11.8, 12.7, 13.3, 14.1, 15.0),
  lower = c(9.1, 9.5, 9.9, 11.0, 11.8, 12.5, 13.2, 14.0),
  upper = c(10.5, 10.7, 11.3, 12.6, 13.6, 14.1, 15.0, 16.0)
)

p_line <- bdb_plot(
  line_data,
  "line",
  time = year,
  y = outcome,
  ci = TRUE,
  ymin = lower,
  ymax = upper,
  title = "BDB Demo: Line Chart",
  subtitle = "Confidence interval included"
)

# 12. Line with treatment marker
p_line_treat <- bdb_plot(
  line_data,
  "line",
  time = year,
  y = outcome,
  ci = TRUE,
  ymin = lower,
  ymax = upper,
  title = "BDB Demo: Line Chart With Treatment",
  subtitle = "Treatment marker enabled",
  treat = TRUE,
  intervention_time = 2021.5
)

# 13. Multi-line chart
multiline_data <- data.frame(
  year = rep(2018:2025, times = 3),
  value = c(
    c(14, 15, 16, 18, 19, 20, 21, 22),
    c(11, 12, 13, 14, 14, 15, 15, 16),
    c(8, 9, 10, 10, 11, 12, 12, 13)
  ),
  series = rep(c("Alpha", "Beta", "Gamma"), each = 8)
)

p_multiline <- bdb_plot(
  multiline_data,
  "multiline",
  time = year,
  y = value,
  group = series,
  title = "BDB Demo: Multi-Line Chart"
)

# 14. Multi-line chart with treatment marker
p_multiline_treat <- bdb_plot(
  multiline_data,
  "multiline",
  time = year,
  y = value,
  group = series,
  title = "BDB Demo: Multi-Line Chart With Treatment",
  treat = TRUE,
  intervention_time = 2021.5
)

# 15. Heatmap
heatmap_data <- expand.grid(
  period = c("Q1", "Q2", "Q3", "Q4"),
  unit = c("North", "South", "East", "West", "Central")
)

heatmap_data$score <- c(
  0.2, 0.8, -0.1, 0.5, 0.3,
  -0.4, 0.1, 0.6, 0.2, -0.2,
  0.7, 0.3, -0.5, 0.4, 0.9,
  0.1, -0.3, 0.2, 0.8, 0.5
)

p_heatmap <- bdb_plot(
  heatmap_data,
  "heatmap",
  x = period,
  y = unit,
  fill = score,
  title = "BDB Demo: Heatmap"
)

# 16. Column dot plot
col_dot_data <- data.frame(
  time = 1:5,
  est = c(2.25, 2.38, 2.30, 2.62, 4.55),
  lo = c(0.65, 1.10, 0.95, 0.85, 3.45),
  hi = c(3.98, 3.72, 3.65, 4.25, 6.02)
)

p_col_dot <- bdb_plot(
  col_dot_data,
  "col-dot",
  x = time,
  y = est,
  ymin = lo,
  ymax = hi,
  title = "BDB Demo: Column Dot Plot",
  x_label = "Time Relative to Treatment",
  y_label = "Effect on Y"
)

# 17. Grouped column dot plot
col_dot_grouped_data <- data.frame(
  time = rep(1:4, each = 2),
  est = c(2.1, 2.4, 2.3, 2.6, 2.5, 2.9, 2.8, 3.2),
  lo = c(1.7, 2.0, 1.9, 2.2, 2.0, 2.4, 2.3, 2.7),
  hi = c(2.5, 2.8, 2.7, 3.0, 3.0, 3.4, 3.3, 3.7),
  grp = rep(c("Control", "Treated"), 4)
)

p_col_dot_grouped <- bdb_plot(
  col_dot_grouped_data,
  "col-dot",
  x = time,
  y = est,
  ymin = lo,
  ymax = hi,
  group = grp,
  title = "BDB Demo: Grouped Column Dot Plot",
  x_label = "Time Relative to Treatment",
  y_label = "Effect on Y"
)

# 18. Bar dot plot
bar_dot_data <- data.frame(
  item = c(
    "Trust in system",
    "Ease of use",
    "Mission fit",
    "Operator confidence",
    "Interface clarity",
    "Training adequacy"
  ),
  est = c(0.42, 0.61, 0.33, 0.57, 0.48, 0.39),
  lo = c(0.21, 0.44, 0.15, 0.38, 0.27, 0.19),
  hi = c(0.64, 0.76, 0.51, 0.73, 0.66, 0.58)
)

p_bar_dot <- bdb_plot(
  bar_dot_data,
  "bar-dot",
  x = item,
  y = est,
  ymin = lo,
  ymax = hi,
  title = "BDB Demo: Bar Dot Plot",
  x_label = "Estimate",
  y_label = NULL
)

# 19. Grouped bar dot plot
bar_dot_grouped_data <- data.frame(
  item = rep(
    c("Trust in system", "Ease of use", "Mission fit", "Operator confidence"),
    each = 2
  ),
  est = c(0.38, 0.49, 0.57, 0.66, 0.31, 0.42, 0.52, 0.63),
  lo = c(0.20, 0.31, 0.42, 0.51, 0.15, 0.27, 0.36, 0.47),
  hi = c(0.55, 0.66, 0.71, 0.79, 0.47, 0.57, 0.66, 0.76),
  grp = rep(c("Wave 1", "Wave 2"), 4)
)

p_bar_dot_grouped <- bdb_plot(
  bar_dot_grouped_data,
  "bar-dot",
  x = item,
  y = est,
  ymin = lo,
  ymax = hi,
  group = grp,
  title = "BDB Demo: Grouped Bar Dot Plot",
  x_label = "Estimate",
  y_label = NULL
)

# 20. Correlation matrix
corr_data <- data.frame(
  FE = rnorm(60, 0.10, 1.00),
  Factor1 = rnorm(60, 0.25, 0.90),
  Factor2 = rnorm(60, -0.05, 0.85),
  Factor3 = rnorm(60, 0.15, 1.10)
)

corr_data$Factor1 <- 0.35 * corr_data$FE + corr_data$Factor1
corr_data$Factor2 <- -0.20 * corr_data$FE + 0.25 * corr_data$Factor1 + corr_data$Factor2
corr_data$Factor3 <- 0.15 * corr_data$Factor1 + corr_data$Factor3

p_corr_matrix <- bdb_plot(
  corr_data,
  "corr-matrix",
  title = "BDB Demo: Correlation Matrix"
)

# 21. Correlation pairs plot with distributions
p_corr_pairs <- bdb_plot(
  corr_data,
  "corr-pairs",
  title = "BDB Demo: Correlation Pairs Plot"
)

# 22. Multi-chart layout
p_multi <- bdb_multiplot(
  p_bar,
  p_line,
  p_hist_grouped,
  p_corr_matrix,
  ncol = 2
)

plots <- list(
  hist = p_hist,
  hist_grouped = p_hist_grouped,
  bar = p_bar,
  grouped = p_grouped,
  stacked = p_stacked,
  col = p_col,
  scatter = p_scatter,
  scatter_reg = p_scatter_reg,
  area = p_area,
  box_whiskers = p_box,
  line = p_line,
  line_treat = p_line_treat,
  multiline = p_multiline,
  multiline_treat = p_multiline_treat,
  heatmap = p_heatmap,
  col_dot = p_col_dot,
  col_dot_grouped = p_col_dot_grouped,
  bar_dot = p_bar_dot,
  bar_dot_grouped = p_bar_dot_grouped,
  corr_matrix = p_corr_matrix,
  corr_pairs = p_corr_pairs
)

for (plot_name in names(plots)) {
  print(plots[[plot_name]])

  plot_width <- 9
  plot_height <- 6

  if (plot_name %in% c("bar_dot", "bar_dot_grouped")) {
    plot_width <- 10
    plot_height <- 7
  }

  if (plot_name == "corr_matrix") {
    plot_width <- 8
    plot_height <- 7
  }

  if (plot_name == "corr_pairs") {
    plot_width <- 11
    plot_height <- 9
  }

  ggsave(
    filename = file.path(demo_dir, paste0(plot_name, ".png")),
    plot = plots[[plot_name]],
    width = plot_width,
    height = plot_height,
    dpi = 180,
    bg = "white"
  )
}

print(p_multi)
ggsave(
  filename = file.path(demo_dir, "multi_chart_demo.png"),
  plot = p_multi,
  width = 12,
  height = 10,
  dpi = 180,
  bg = "white"
)

p_multi <- bdb_multiplot(
  p_bar,
  p_line,
  p_hist_grouped,
  p_corr_matrix,
  ncol = 2
)
print(p_multi)

p_multi <- bdb_multiplot(
  p_bar,
  p_line,
  p_hist_grouped,
  p_corr_matrix,
  ncol = 2,
  collect_legend = FALSE
)



message("BDB full chart demo complete.")
message("Demo outputs written to: ", demo_dir)
