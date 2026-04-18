source("R/bdb-plots.R")

# Demo data for a simple bar chart
bar_demo <- data.frame(
  program_stage = c("Baseline", "Pilot", "Fielded", "Sustainment"),
  score = c(14.2, 18.9, 16.8, 20.4)
)

# Demo data for a line chart with confidence intervals
line_demo <- data.frame(
  year = 2018:2025,
  outcome = c(9.8, 10.1, 10.6, 11.8, 12.7, 13.3, 14.1, 15.0),
  lower = c(9.1, 9.5, 9.9, 11.0, 11.8, 12.5, 13.2, 14.0),
  upper = c(10.5, 10.7, 11.3, 12.6, 13.6, 14.1, 15.0, 16.0)
)

# Demo data for a grouped scatter chart
scatter_demo <- data.frame(
  readiness = c(62, 68, 71, 75, 80, 84, 88, 91),
  performance = c(58, 61, 67, 70, 73, 79, 83, 87),
  phase = c("Pre", "Pre", "Pre", "Transition", "Transition", "Post", "Post", "Post")
)

p_bar <- bdb_plot(
  bar_demo,
  "bar",
  x = program_stage,
  y = score,
  title = "BDB Demo: Bar Chart",
  y_label = "Composite Score"
)

p_line <- bdb_plot(
  line_demo,
  "line",
  time = year,
  y = outcome,
  ci = TRUE,
  ymin = lower,
  ymax = upper,
  title = "BDB Demo: Line Chart",
  subtitle = "Line plot with confidence interval",
  intervention_time = 2021.5
)

p_scatter <- bdb_plot(
  scatter_demo,
  "scatter",
  x = readiness,
  y = performance,
  group = phase,
  title = "BDB Demo: Scatter Chart"
)

print(p_bar)
print(p_line)
print(p_scatter)

ggplot2::ggsave("vscode_demo_bar.png", p_bar, width = 9, height = 6, dpi = 180, bg = "white")
ggplot2::ggsave("vscode_demo_line.png", p_line, width = 10, height = 6.5, dpi = 180, bg = "white")
ggplot2::ggsave("vscode_demo_scatter.png", p_scatter, width = 9, height = 6, dpi = 180, bg = "white")

message("BDB demo complete.")
message("Generated files:")
message(" - vscode_demo_bar.png")
message(" - vscode_demo_line.png")
message(" - vscode_demo_scatter.png")
