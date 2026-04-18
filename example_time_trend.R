source("time_trend_style.R")

set.seed(7)

time_points <- 1:30
treated_avg <- c(
  15.8, 13.6, 13.2, 20.5, 8.4, 19.2, 4.8, 12.1, 12.9, 12.2,
  13.7, 9.8, 10.3, 9.3, 8.9, 11.1, 20.5, 17.6, 14.3, 15.9,
  9.6, 5.2, 17.1, 11.4, 11.4, 21.8, 13.7, 8.6, 24.6, 20.9
)

control_avg <- c(
  15.5, 13.5, 13.3, 20.1, 9.1, 19.0, 4.4, 12.0, 12.2, 11.9,
  13.9, 9.7, 10.8, 8.8, 9.3, 11.0, 20.6, 17.8, 15.2, 16.0,
  8.1, 3.4, 14.3, 8.2, 6.0, 16.5, 4.9, 0.7, 15.1, 11.2
)

treated_band <- runif(length(time_points), min = 3.4, max = 8.1)
control_band <- runif(length(time_points), min = 3.8, max = 10.0)

chart_df <- data.frame(
  time = time_points,
  treated_avg = treated_avg,
  treated_lo = treated_avg - treated_band,
  treated_hi = treated_avg + treated_band,
  control_avg = control_avg,
  control_lo = control_avg - control_band,
  control_hi = control_avg + control_band
)

p <- make_time_trend_chart(
  chart_df,
  title = "Treated vs Estimated Counterfactuals",
  x_label = "Time",
  intervention_time = 20.5
)

ggsave(
  filename = "example_time_trend.png",
  plot = p,
  width = 13,
  height = 8.2,
  dpi = 180,
  bg = "white"
)
