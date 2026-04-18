setwd("c:/Users/debru/OneDrive - University of Southern California/2026 - Synth Contol Project")

library(ggplot2)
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

# 2. Simple bar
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

# 3. Grouped columns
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

# 4. Stacked
p_stacked <- bdb_plot(
  grouped_data,
  "stacked",
  x = year,
  y = amount,
  group = segment,
  title = "BDB Demo: Stacked Bar Chart",
  y_label = "Budget Share"
)

# 5. Column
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

# 6. Scatter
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

# 7. Scatter with regression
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

# 8. Area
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

# 9. Box-whiskers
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

# 10. Line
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
  subtitle = "Confidence interval included",
  intervention_time = 2021.5
)

# 11. Multi-line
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
  title = "BDB Demo: Multi-Line Chart",
  intervention_time = 2021.5
)

# 12. Heatmap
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

plots <- list(
  hist = p_hist,
  bar = p_bar,
  grouped = p_grouped,
  stacked = p_stacked,
  col = p_col,
  scatter = p_scatter,
  scatter_reg = p_scatter_reg,
  area = p_area,
  box_whiskers = p_box,
  line = p_line,
  multiline = p_multiline,
  heatmap = p_heatmap
)

for (plot_name in names(plots)) {
  print(plots[[plot_name]])
  ggsave(
    filename = file.path(demo_dir, paste0(plot_name, ".png")),
    plot = plots[[plot_name]],
    width = 9,
    height = 6,
    dpi = 180,
    bg = "white"
  )
}

message("BDB chart demo complete.")
message("Demo outputs written to: ", demo_dir)
