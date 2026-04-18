source("R/bdb-plots.R")

bar_data <- data.frame(
  category = c("Baseline", "Pilot", "Fielded", "Sustainment"),
  value = c(14.2, 18.9, 16.8, 20.4)
)

line_data <- data.frame(
  year = 2018:2025,
  outcome = c(9.8, 10.1, 10.6, 11.8, 12.7, 13.3, 14.1, 15.0),
  lower = c(9.1, 9.5, 9.9, 11.0, 11.8, 12.5, 13.2, 14.0),
  upper = c(10.5, 10.7, 11.3, 12.6, 13.6, 14.1, 15.0, 16.0)
)

scatter_data <- data.frame(
  readiness = c(62, 68, 71, 75, 80, 84, 88, 91),
  performance = c(58, 61, 67, 70, 73, 79, 83, 87),
  phase = c("Pre", "Pre", "Pre", "Transition", "Transition", "Post", "Post", "Post")
)

p_bar <- bdb_plot(
  bar_data,
  "bar",
  x = category,
  y = value,
  title = "Program Phase Comparison",
  y_label = "Composite Score"
)

p_line <- bdb_plot(
  line_data,
  "line",
  time = year,
  y = outcome,
  ci = TRUE,
  ymin = lower,
  ymax = upper,
  title = "Outcome Trend With Confidence Band",
  subtitle = "Example of the standardized line treatment",
  intervention_time = 2021.5
)

p_scatter <- bdb_plot(
  scatter_data,
  "scatter",
  x = readiness,
  y = performance,
  group = phase,
  title = "Readiness vs Performance",
  subtitle = "Grouped scatter example"
)

ggplot2::ggsave("demo_bar.png", p_bar, width = 9, height = 6, dpi = 180, bg = "white")
ggplot2::ggsave("demo_line.png", p_line, width = 10, height = 6.5, dpi = 180, bg = "white")
ggplot2::ggsave("demo_scatter.png", p_scatter, width = 9, height = 6, dpi = 180, bg = "white")
