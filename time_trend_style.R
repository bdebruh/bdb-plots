library(ggplot2)

# Reusable chart builder for treated-vs-counterfactual time trend visuals.
make_time_trend_chart <- function(
  data,
  title = "Treated vs Estimated Counterfactuals",
  x_label = "Time",
  y_label = NULL,
  intervention_time = NULL,
  show_event_bars = TRUE,
  event_bar_height = NULL
) {
  required_cols <- c(
    "time",
    "treated_avg",
    "treated_lo",
    "treated_hi",
    "control_avg",
    "control_lo",
    "control_hi"
  )

  missing_cols <- setdiff(required_cols, names(data))
  if (length(missing_cols) > 0) {
    stop(
      paste("Missing required columns:", paste(missing_cols, collapse = ", ")),
      call. = FALSE
    )
  }

  y_min <- min(c(data$treated_lo, data$control_lo), na.rm = TRUE)
  y_max <- max(c(data$treated_hi, data$control_hi), na.rm = TRUE)
  y_span <- y_max - y_min

  if (is.null(event_bar_height)) {
    event_bar_height <- max(y_span * 0.14, 1)
  }

  event_bar_df <- transform(
    data.frame(time = data$time),
    ymin = y_min,
    ymax = y_min + event_bar_height,
    label_y = y_min + event_bar_height + y_span * 0.015
  )

  p <- ggplot(data, aes(x = time)) +
    geom_ribbon(
      aes(ymin = control_lo, ymax = control_hi, fill = "Controls (5-95% Quantiles)"),
      alpha = 0.22
    ) +
    geom_ribbon(
      aes(ymin = treated_lo, ymax = treated_hi, fill = "Treated (5-95% Quantiles)"),
      alpha = 0.20
    ) +
    geom_line(
      aes(y = treated_avg, color = "Treated Average", linetype = "Treated Average"),
      linewidth = 1.05
    ) +
    geom_line(
      aes(y = control_avg, color = "Estimated Y(0) Average", linetype = "Estimated Y(0) Average"),
      linewidth = 1.0
    )

  if (!is.null(intervention_time)) {
    p <- p +
      geom_vline(
        xintercept = intervention_time,
        linewidth = 3,
        alpha = 0.20,
        color = "#4D4D4D"
      )
  }

  if (show_event_bars) {
    p <- p +
      geom_rect(
        data = event_bar_df,
        aes(
          xmin = time - 0.2,
          xmax = time + 0.2,
          ymin = ymin,
          ymax = ymax
        ),
        inherit.aes = FALSE,
        fill = "#D7D7D7",
        color = "#A6A6A6",
        linewidth = 0.7,
        alpha = 0.60
      )
  }

  p +
    scale_color_manual(
      values = c(
        "Treated Average" = "#111111",
        "Estimated Y(0) Average" = "#3A74B5"
      ),
      breaks = c("Treated Average", "Estimated Y(0) Average")
    ) +
    scale_fill_manual(
      values = c(
        "Treated (5-95% Quantiles)" = "#808080",
        "Controls (5-95% Quantiles)" = "#A9C4E7"
      ),
      breaks = c("Treated (5-95% Quantiles)", "Controls (5-95% Quantiles)")
    ) +
    scale_linetype_manual(
      values = c(
        "Treated Average" = "solid",
        "Estimated Y(0) Average" = "longdash"
      ),
      breaks = c("Treated Average", "Estimated Y(0) Average")
    ) +
    guides(
      color = guide_legend(order = 1, override.aes = list(linewidth = 1.2)),
      linetype = "none",
      fill = guide_legend(order = 2)
    ) +
    scale_x_continuous(breaks = pretty(data$time, n = min(length(unique(data$time)), 8))) +
    labs(
      title = title,
      x = x_label,
      y = y_label,
      color = NULL,
      fill = NULL
    ) +
    coord_cartesian(clip = "off") +
    theme_minimal(base_size = 16) +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 20, margin = margin(b = 18)),
      axis.title.x = element_text(size = 20, color = "#111111"),
      axis.title.y = element_text(size = 18, color = "#111111"),
      axis.text = element_text(size = 14, color = "#3A3A3A"),
      panel.grid.major = element_line(color = "#D9D9D9", linewidth = 0.8),
      panel.grid.minor = element_line(color = "#E7E7E7", linewidth = 0.5),
      panel.border = element_rect(color = "#666666", fill = NA, linewidth = 0.9),
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.box = "horizontal",
      legend.spacing.x = unit(0.8, "cm"),
      legend.key.width = unit(1.8, "cm"),
      legend.text = element_text(size = 13),
      plot.margin = margin(18, 20, 22, 20)
    )
}
