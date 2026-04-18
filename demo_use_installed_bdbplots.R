project_dir <- normalizePath(".", winslash = "/", mustWork = TRUE)
local_lib <- file.path(project_dir, "_local_r_libs")

.libPaths(c(local_lib, .libPaths()))
library(bdbplots)

bar_demo <- data.frame(
  program_stage = c("Baseline", "Pilot", "Fielded", "Sustainment"),
  score = c(14.2, 18.9, 16.8, 20.4)
)

line_demo <- data.frame(
  year = 2018:2025,
  outcome = c(9.8, 10.1, 10.6, 11.8, 12.7, 13.3, 14.1, 15.0),
  lower = c(9.1, 9.5, 9.9, 11.0, 11.8, 12.5, 13.2, 14.0),
  upper = c(10.5, 10.7, 11.3, 12.6, 13.6, 14.1, 15.0, 16.0)
)

p <- bdb_plot(
  line_demo,
  "line",
  time = year,
  y = outcome,
  ci = TRUE,
  ymin = lower,
  ymax = upper,
  title = "Installed Package Demo",
  subtitle = "Loaded through library(bdbplots)",
  intervention_time = 2021.5
)

print(p)
ggplot2::ggsave("installed_bdbplots_demo.png", p, width = 10, height = 6.5, dpi = 180, bg = "white")

message("library(bdbplots) loaded successfully.")
