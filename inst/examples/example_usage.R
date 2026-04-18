library(ggplot2)

source("R/bdb-plots.R")

bar_data <- data.frame(
  varX = c("A", "B", "C"),
  varY = c(12, 18, 15)
)

line_data <- data.frame(
  year = 2018:2024,
  outcome = c(10.2, 10.8, 11.1, 13.0, 13.7, 14.4, 15.2),
  lower = c(9.5, 10.1, 10.5, 12.1, 12.9, 13.4, 14.2),
  upper = c(10.8, 11.4, 11.8, 13.9, 14.5, 15.3, 16.1)
)

p_bar <- bdb_plot(bar_data, "bar", x = varX, y = varY, title = "Example Bar")
p_line <- bdb_plot(
  line_data,
  "line",
  time = year,
  y = outcome,
  ci = TRUE,
  ymin = lower,
  ymax = upper,
  title = "Example Line"
)

print(p_bar)
print(p_line)
