.bdb_palette <- list(
  ink = "#111111",
  steel = "#4A4A4A",
  border = "#7A7A7A",
  grid_major = "#ECECEC",
  grid_minor = "#F6F6F6",
  primary = "#4E79A7",
  secondary = "#F28E2B",
  tertiary = "#59A14F",
  quaternary = "#E15759",
  quinary = "#76B7B2",
  senary = "#EDC948",
  septenary = "#B07AA1",
  octonary = "#FF9DA7",
  nonary = "#9C755F",
  denary = "#BAB0AC",
  fill_primary = "#4E79A7",
  fill_secondary = "#DCE6F2",
  fill_neutral = "#ECECEC",
  fill_accent = "#EAF1F8",
  intervention = "#737373"
)

.bdb_theme <- function(base_size = 16) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(hjust = 0.5, face = "bold", size = 18, margin = ggplot2::margin(b = 10)),
      plot.subtitle = ggplot2::element_text(hjust = 0.5, size = 11.5, color = .bdb_palette$steel, margin = ggplot2::margin(b = 8)),
      axis.title.x = ggplot2::element_text(size = 16, color = .bdb_palette$ink),
      axis.title.y = ggplot2::element_text(size = 16, color = .bdb_palette$ink),
      axis.text = ggplot2::element_text(size = 11.5, color = .bdb_palette$steel),
      panel.grid.major = ggplot2::element_line(color = .bdb_palette$grid_major, linewidth = 0.30),
      panel.grid.minor = ggplot2::element_line(color = .bdb_palette$grid_minor, linewidth = 0.18),
      panel.border = ggplot2::element_rect(color = .bdb_palette$border, fill = NA, linewidth = 0.35),
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.box = "horizontal",
      legend.spacing.x = grid::unit(0.55, "cm"),
      legend.key.width = grid::unit(1.4, "cm"),
      legend.title = ggplot2::element_blank(),
      legend.text = ggplot2::element_text(size = 11),
      plot.margin = ggplot2::margin(14, 16, 18, 16)
    )
}

.bdb_resolve_col <- function(data, expr, label) {
  if (is.null(expr)) {
    return(NULL)
  }

  if (is.character(expr)) {
    col_name <- expr[[1]]
  } else if (is.symbol(expr)) {
    col_name <- as.character(expr)
  } else {
    col_name <- deparse(expr)
  }

  if (!col_name %in% names(data)) {
    stop(sprintf("Column '%s' supplied to %s was not found in data.", col_name, label), call. = FALSE)
  }

  col_name
}

.bdb_is_discrete <- function(x) {
  is.factor(x) || is.character(x) || is.logical(x)
}

`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

.bdb_pick_col <- function(data, candidates = NULL, predicate = NULL, exclude = character()) {
  cols <- setdiff(names(data), exclude)

  if (!is.null(candidates)) {
    lowered <- tolower(cols)
    candidate_match <- match(tolower(candidates), lowered, nomatch = 0L)
    if (any(candidate_match > 0L)) {
      return(cols[candidate_match[candidate_match > 0L][1]])
    }
  }

  if (is.null(predicate)) {
    return(NULL)
  }

  matches <- cols[vapply(data[cols], predicate, logical(1))]
  if (length(matches) == 0) {
    return(NULL)
  }

  matches[[1]]
}

.bdb_guess_mapping <- function(data, type, x_col = NULL, y_col = NULL, group_col = NULL, fill_col = NULL, ymin_col = NULL, ymax_col = NULL) {
  numeric_cols <- names(data)[vapply(data, is.numeric, logical(1))]
  discrete_cols <- names(data)[vapply(data, .bdb_is_discrete, logical(1))]
  used <- function(...) unique(Filter(Negate(is.null), c(...)))

  if (type %in% c("bar", "col", "grouped", "stacked")) {
    x_col <- x_col %||% .bdb_pick_col(data, c("category", "label", "item", "name", "stage", "milestone", "cohort", "group", "segment"), .bdb_is_discrete, used(y_col, group_col))
    y_col <- y_col %||% .bdb_pick_col(data, c("value", "total", "amount", "estimate", "est", "score", "outcome", "metric", "count", "volume"), is.numeric, used(x_col, group_col))
    if (type %in% c("grouped", "stacked")) {
      group_col <- group_col %||% .bdb_pick_col(data, c("group", "grp", "series", "segment", "phase", "type"), .bdb_is_discrete, used(x_col, y_col))
      if (is.null(group_col) && length(discrete_cols) >= 2) {
        group_col <- setdiff(discrete_cols, x_col)[1]
      }
    }
  }

  if (type == "hist") {
    x_col <- x_col %||% .bdb_pick_col(data, c("value", "estimate", "score", "amount", "outcome", "metric"), is.numeric)
    if (is.null(x_col) && length(numeric_cols) > 0) {
      x_col <- numeric_cols[1]
    }
    group_col <- group_col %||% .bdb_pick_col(data, c("group", "grp", "series", "segment", "phase", "type"), .bdb_is_discrete, used(x_col))
  }

  if (type %in% c("line", "multiline", "area")) {
    x_col <- x_col %||% .bdb_pick_col(data, c("time", "year", "date", "period", "month", "quarter", "wave"), function(z) is.numeric(z) || inherits(z, "Date"), used(y_col, group_col))
    y_col <- y_col %||% .bdb_pick_col(data, c("value", "outcome", "estimate", "est", "score", "amount", "metric", "volume"), is.numeric, used(x_col, group_col))
    if (is.null(x_col) && length(numeric_cols) >= 2) {
      x_col <- numeric_cols[1]
    }
    if (is.null(y_col) && length(setdiff(numeric_cols, x_col)) >= 1) {
      y_col <- setdiff(numeric_cols, x_col)[1]
    }
    ymin_col <- ymin_col %||% .bdb_pick_col(data, c("lower", "lo", "lcl", "ymin", "min"), is.numeric, used(x_col, y_col, group_col, ymax_col))
    ymax_col <- ymax_col %||% .bdb_pick_col(data, c("upper", "hi", "ucl", "ymax", "max"), is.numeric, used(x_col, y_col, group_col, ymin_col))
    if (type == "multiline") {
      group_col <- group_col %||% .bdb_pick_col(data, c("group", "grp", "series", "segment", "phase", "type"), .bdb_is_discrete, used(x_col, y_col))
      if (is.null(group_col) && length(discrete_cols) > 0) {
        group_col <- discrete_cols[1]
      }
    }
  }

  if (type %in% c("scatter", "scatter-reg")) {
    if (is.null(x_col) && length(numeric_cols) >= 1) {
      x_col <- .bdb_pick_col(data, c("x", "readiness", "investment", "predictor"), is.numeric, used(y_col, group_col)) %||% numeric_cols[1]
    }
    if (is.null(y_col) && length(setdiff(numeric_cols, x_col)) >= 1) {
      y_col <- .bdb_pick_col(data, c("y", "outcome", "performance", "response"), is.numeric, used(x_col, group_col)) %||% setdiff(numeric_cols, x_col)[1]
    }
    group_col <- group_col %||% .bdb_pick_col(data, c("group", "grp", "series", "segment", "phase", "type"), .bdb_is_discrete, used(x_col, y_col))
  }

  if (type %in% c("col-dot", "bar-dot")) {
    x_col <- x_col %||% .bdb_pick_col(data, c("category", "label", "item", "name", "time", "year", "period", "wave"), function(z) .bdb_is_discrete(z) || is.numeric(z), used(y_col, group_col))
    y_col <- y_col %||% .bdb_pick_col(data, c("estimate", "est", "value", "score", "amount", "outcome"), is.numeric, used(x_col, group_col))
    ymin_col <- ymin_col %||% .bdb_pick_col(data, c("lower", "lo", "lcl", "ymin", "min"), is.numeric, used(x_col, y_col, group_col, ymax_col))
    ymax_col <- ymax_col %||% .bdb_pick_col(data, c("upper", "hi", "ucl", "ymax", "max"), is.numeric, used(x_col, y_col, group_col, ymin_col))
    group_col <- group_col %||% .bdb_pick_col(data, c("group", "grp", "series", "segment", "phase", "type"), .bdb_is_discrete, used(x_col, y_col, ymin_col, ymax_col))
  }

  if (type == "heatmap") {
    x_col <- x_col %||% .bdb_pick_col(data, c("x", "period", "time", "year", "column"), .bdb_is_discrete, used(y_col, fill_col))
    y_col <- y_col %||% .bdb_pick_col(data, c("y", "unit", "row", "group", "category"), .bdb_is_discrete, used(x_col, fill_col))
    if (is.null(x_col) && length(discrete_cols) >= 1) {
      x_col <- discrete_cols[1]
    }
    if (is.null(y_col) && length(setdiff(discrete_cols, x_col)) >= 1) {
      y_col <- setdiff(discrete_cols, x_col)[1]
    }
    fill_col <- fill_col %||% .bdb_pick_col(data, c("fill", "score", "value", "corr", "estimate"), is.numeric, used(x_col, y_col))
    if (is.null(fill_col) && length(numeric_cols) >= 1) {
      fill_col <- setdiff(numeric_cols, c(x_col, y_col))[1]
    }
  }

  if (type == "box-whiskers") {
    y_col <- y_col %||% .bdb_pick_col(data, c("value", "outcome", "score", "estimate", "amount"), is.numeric, used(x_col, group_col))
    x_col <- x_col %||% .bdb_pick_col(data, c("category", "group", "grp", "cohort", "segment", "phase", "type"), .bdb_is_discrete, used(y_col, group_col))
    group_col <- group_col %||% .bdb_pick_col(data, c("group", "grp", "cohort", "segment", "phase", "type"), .bdb_is_discrete, used(x_col, y_col))
  }

  list(
    x = x_col,
    y = y_col,
    group = group_col,
    fill = fill_col,
    ymin = ymin_col,
    ymax = ymax_col
  )
}

.bdb_label_values <- function(x) {
  if (is.numeric(x)) {
    ifelse(abs(x) >= 100 | abs(x - round(x)) < 1e-08, format(round(x, 0), trim = TRUE, scientific = FALSE), format(round(x, 1), trim = TRUE, scientific = FALSE))
  } else {
    as.character(x)
  }
}

.bdb_default_title <- function(type) {
  switch(
    type,
    bar = "Bar Comparison",
    stacked = "Stacked Bar Comparison",
    col = "Column Chart",
    grouped = "Grouped Column Chart",
    `col-dot` = "Column Dot Plot",
    `bar-dot` = "Bar Dot Plot",
    hist = "Histogram",
    line = "Trend Over Time",
    multiline = "Multi-Line Chart",
    scatter = "Scatter Comparison",
    `scatter-reg` = "Scatter With Regression Line",
    area = "Area Chart",
    heatmap = "Heatmap",
    `corr-matrix` = "Correlation Matrix",
    `corr-pairs` = "Correlation Pairs Plot",
    `box-whiskers` = "Box-and-Whisker Plot",
    "BDB Chart"
  )
}

.bdb_normalize_type <- function(type) {
  normalized <- tolower(as.character(type[[1]]))
  alias_map <- c(
    histogram = "hist",
    histographm = "hist",
    histgaphm = "hist",
    columns = "col",
    column = "col",
    groupedbar = "grouped",
    grouped_bar = "grouped",
    "grouped-bar" = "grouped",
    groupedcol = "grouped",
    grouped_col = "grouped",
    coldot = "col-dot",
    col_dot = "col-dot",
    "col-dot" = "col-dot",
    bardot = "bar-dot",
    bar_dot = "bar-dot",
    "bar-dot" = "bar-dot",
    stackedbar = "stacked",
    stacked_bar = "stacked",
    "stacked-bar" = "stacked",
    multline = "multiline",
    multi_line = "multiline",
    "multi-line" = "multiline",
    multiline = "multiline",
    scatterplot = "scatter",
    scatterplor = "scatter",
    scatterreg = "scatter-reg",
    scatter_reg = "scatter-reg",
    "scatter-reg" = "scatter-reg",
    scatterwithregression = "scatter-reg",
    box = "box-whiskers",
    boxplot = "box-whiskers",
    box_whiskers = "box-whiskers",
    "box-whiskers" = "box-whiskers",
    boxwhiskers = "box-whiskers",
    heat = "heatmap",
    heat_map = "heatmap",
    corr = "corr-matrix",
    correlation = "corr-matrix",
    correlation_matrix = "corr-matrix",
    "corr-matrix" = "corr-matrix",
    corrpairs = "corr-pairs",
    corr_pairs = "corr-pairs",
    "corr-pairs" = "corr-pairs",
    pairscorr = "corr-pairs",
    pairs = "corr-pairs"
  )

  if (normalized %in% names(alias_map)) {
    return(unname(alias_map[[normalized]]))
  }

  normalized
}

.bdb_series_scale <- function(n) {
  base_colors <- c(
    .bdb_palette$primary,
    .bdb_palette$secondary,
    .bdb_palette$tertiary,
    .bdb_palette$quaternary,
    .bdb_palette$quinary,
    .bdb_palette$senary,
    .bdb_palette$septenary,
    .bdb_palette$octonary,
    .bdb_palette$nonary,
    .bdb_palette$denary
  )

  if (n <= length(base_colors)) {
    return(base_colors[seq_len(n)])
  }

  grDevices::colorRampPalette(base_colors)(n)
}

.bdb_prepare_bar_data <- function(data, x, group = NULL) {
  data[[x]] <- factor(data[[x]], levels = unique(data[[x]]))

  if (!is.null(group)) {
    data[[group]] <- factor(data[[group]], levels = unique(data[[group]]))
  }

  data
}

.bdb_apply_labels <- function(plot, title, subtitle, x_label, y_label) {
  plot +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      x = x_label,
      y = y_label
    ) +
    ggplot2::coord_cartesian(clip = "off") +
    .bdb_theme()
}

.bdb_apply_bar_layout <- function(plot, title, subtitle, x_label, y_label, ymin = 0, ymax = NULL) {
  plot +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      x = x_label,
      y = y_label
    ) +
    ggplot2::scale_y_continuous(
      limits = c(ymin, ymax),
      expand = ggplot2::expansion(mult = c(0, 0.03))
    ) +
    ggplot2::coord_cartesian(clip = "off") +
    .bdb_theme()
}

.bdb_apply_distribution_layout <- function(plot, title, subtitle, x_label, y_label) {
  plot +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      x = x_label,
      y = y_label
    ) +
    .bdb_theme()
}

.bdb_add_intervention <- function(plot, intervention_time) {
  if (is.null(intervention_time)) {
    return(plot)
  }

  plot +
    ggplot2::geom_vline(
      xintercept = intervention_time,
      linewidth = 1.6,
      alpha = 0.16,
      color = .bdb_palette$intervention
    )
}

.bdb_build_bar <- function(data, x, y, group = NULL, title, subtitle, x_label, y_label, position = "dodge", labels = NULL) {
  if (is.null(x) || is.null(y)) {
    stop("Bar charts require x and y columns.", call. = FALSE)
  }

  if (!position %in% c("dodge", "stack")) {
    stop("Bar charts support position = 'dodge' or 'stack'.", call. = FALSE)
  }

  data <- .bdb_prepare_bar_data(data, x, group)

  x_sym <- rlang::sym(x)
  y_sym <- rlang::sym(y)
  y_values <- data[[y]]

  y_min <- min(0, y_values, na.rm = TRUE)
  if (!is.null(group) && position == "stack") {
    y_max <- max(stats::aggregate(data[[y]], by = list(data[[x]]), FUN = sum)$x, na.rm = TRUE)
  } else {
    y_max <- max(y_values, na.rm = TRUE)
  }

  if (is.null(labels)) {
    labels <- is.null(group)
  }

  if (is.null(group)) {
    plot <- ggplot2::ggplot(data, ggplot2::aes(x = !!x_sym, y = !!y_sym)) +
      ggplot2::geom_col(width = 0.56, fill = .bdb_palette$fill_primary, alpha = 0.92)

    if (isTRUE(labels)) {
      data$.bdb_label <- .bdb_label_values(data[[y]])
      plot <- plot +
        ggplot2::geom_text(
          data = data,
          ggplot2::aes(label = .data$.bdb_label),
          vjust = ifelse(data[[y]] >= 0, -0.35, 1.15),
          size = 3.6,
          color = .bdb_palette$ink
        )
    }
  } else {
    groups <- unique(as.character(data[[group]]))
    group_sym <- rlang::sym(group)
    plot <- ggplot2::ggplot(data, ggplot2::aes(x = !!x_sym, y = !!y_sym, fill = !!group_sym)) +
      ggplot2::geom_col(
        position = if (position == "dodge") ggplot2::position_dodge(width = 0.66) else "stack",
        width = 0.54,
        alpha = 0.92
      ) +
      ggplot2::scale_fill_manual(values = .bdb_series_scale(length(groups)))

    if (isTRUE(labels)) {
      data$.bdb_label <- .bdb_label_values(data[[y]])
      if (position == "stack") {
        plot <- plot +
          ggplot2::geom_text(
            data = data,
            ggplot2::aes(label = .data$.bdb_label),
            position = ggplot2::position_stack(vjust = 0.5),
            size = 3.2,
            color = "white"
          )
      } else {
        plot <- plot +
          ggplot2::geom_text(
            data = data,
            ggplot2::aes(label = .data$.bdb_label, group = !!group_sym),
            position = ggplot2::position_dodge(width = 0.66),
            vjust = -0.35,
            size = 3.1,
            color = .bdb_palette$ink
          )
      }
    }
  }

  label_headroom <- if (isTRUE(labels) && all(y_values >= 0, na.rm = TRUE)) 1.10 else 1.03
  .bdb_apply_bar_layout(plot, title, subtitle, x_label, y_label, ymin = y_min, ymax = y_max * label_headroom)
}

.bdb_build_line <- function(
  data,
  x,
  y,
  group = NULL,
  ci = FALSE,
  ymin = NULL,
  ymax = NULL,
  title,
  subtitle,
  x_label,
  y_label,
  intervention_time = NULL,
  show_treatment = FALSE
) {
  if (is.null(y)) {
    stop("Line charts require a y column.", call. = FALSE)
  }

  if (is.null(x)) {
    stop("Line charts require x or time.", call. = FALSE)
  }

  if (isTRUE(ci) && (is.null(ymin) || is.null(ymax))) {
    stop("When ci = TRUE, ymin and ymax columns are required.", call. = FALSE)
  }

  x_sym <- rlang::sym(x)
  y_sym <- rlang::sym(y)

  if (is.null(group)) {
    plot <- ggplot2::ggplot(data, ggplot2::aes(x = !!x_sym, y = !!y_sym))

    if (isTRUE(ci)) {
      ymin_sym <- rlang::sym(ymin)
      ymax_sym <- rlang::sym(ymax)
      plot <- plot +
        ggplot2::geom_ribbon(
          ggplot2::aes(ymin = !!ymin_sym, ymax = !!ymax_sym),
          fill = .bdb_palette$fill_secondary,
          alpha = 0.18
        )
    }

    plot <- plot +
      ggplot2::geom_line(color = .bdb_palette$primary, linewidth = 0.8)
  } else {
    groups <- unique(as.character(data[[group]]))
    scale_values <- .bdb_series_scale(length(groups))
    group_sym <- rlang::sym(group)

    plot <- ggplot2::ggplot(
      data,
      ggplot2::aes(
        x = !!x_sym,
        y = !!y_sym,
        color = !!group_sym,
        group = !!group_sym
      )
    )

    if (isTRUE(ci)) {
      ymin_sym <- rlang::sym(ymin)
      ymax_sym <- rlang::sym(ymax)
      plot <- plot +
        ggplot2::geom_ribbon(
          ggplot2::aes(
            ymin = !!ymin_sym,
            ymax = !!ymax_sym,
            fill = !!group_sym,
            group = !!group_sym
          ),
          alpha = 0.14,
          color = NA
        )
    }

    plot <- plot +
      ggplot2::geom_line(linewidth = 0.8) +
      ggplot2::scale_color_manual(values = scale_values) +
      ggplot2::scale_fill_manual(values = scale_values)
  }

  if (isTRUE(show_treatment) && !is.null(intervention_time)) {
    plot <- .bdb_add_intervention(plot, intervention_time)
  }

  .bdb_apply_labels(plot, title, subtitle, x_label, y_label)
}

.bdb_build_scatter <- function(data, x, y, group = NULL, title, subtitle, x_label, y_label) {
  if (is.null(x) || is.null(y)) {
    stop("Scatter charts require x and y columns.", call. = FALSE)
  }

  x_sym <- rlang::sym(x)
  y_sym <- rlang::sym(y)

  if (is.null(group)) {
    plot <- ggplot2::ggplot(data, ggplot2::aes(x = !!x_sym, y = !!y_sym)) +
      ggplot2::geom_point(size = 2.4, color = .bdb_palette$secondary, alpha = 0.82)
  } else {
    groups <- unique(as.character(data[[group]]))
    group_sym <- rlang::sym(group)
    plot <- ggplot2::ggplot(data, ggplot2::aes(x = !!x_sym, y = !!y_sym, color = !!group_sym)) +
      ggplot2::geom_point(size = 2.4, alpha = 0.82) +
      ggplot2::scale_color_manual(values = .bdb_series_scale(length(groups)))
  }

  .bdb_apply_labels(plot, title, subtitle, x_label, y_label)
}

.bdb_build_scatter_reg <- function(data, x, y, group = NULL, title, subtitle, x_label, y_label) {
  if (is.null(x) || is.null(y)) {
    stop("Scatter-reg charts require x and y columns.", call. = FALSE)
  }

  x_sym <- rlang::sym(x)
  y_sym <- rlang::sym(y)

  if (is.null(group)) {
    plot <- ggplot2::ggplot(data, ggplot2::aes(x = !!x_sym, y = !!y_sym)) +
      ggplot2::geom_point(size = 2.4, color = .bdb_palette$primary, alpha = 0.82) +
      ggplot2::geom_smooth(method = "lm", se = FALSE, linewidth = 0.8, color = .bdb_palette$quaternary)
  } else {
    groups <- unique(as.character(data[[group]]))
    group_sym <- rlang::sym(group)
    scale_values <- .bdb_series_scale(length(groups))
    plot <- ggplot2::ggplot(data, ggplot2::aes(x = !!x_sym, y = !!y_sym, color = !!group_sym)) +
      ggplot2::geom_point(size = 2.4, alpha = 0.82) +
      ggplot2::geom_smooth(method = "lm", se = FALSE, linewidth = 0.8) +
      ggplot2::scale_color_manual(values = scale_values)
  }

  .bdb_apply_labels(plot, title, subtitle, x_label, y_label)
}

.bdb_build_heatmap <- function(data, x, y, fill, title, subtitle, x_label, y_label) {
  if (is.null(x) || is.null(y) || is.null(fill)) {
    stop("Heatmaps require x, y, and fill columns.", call. = FALSE)
  }

  data <- .bdb_prepare_bar_data(data, x, NULL)
  data[[y]] <- factor(data[[y]], levels = rev(unique(data[[y]])))

  x_sym <- rlang::sym(x)
  y_sym <- rlang::sym(y)
  fill_sym <- rlang::sym(fill)

  plot <- ggplot2::ggplot(data, ggplot2::aes(x = !!x_sym, y = !!y_sym, fill = !!fill_sym)) +
    ggplot2::geom_tile(color = "white", linewidth = 0.35) +
    ggplot2::scale_fill_gradient2(
      low = "#4E79A7",
      mid = "#F7F7F7",
      high = "#E15759",
      midpoint = median(data[[fill]], na.rm = TRUE)
    )

  .bdb_apply_distribution_layout(plot, title, subtitle, x_label, y_label)
}

.bdb_build_col_dot <- function(data, x, y, ymin, ymax, group = NULL, title, subtitle, x_label, y_label, labels = NULL) {
  if (is.null(x) || is.null(y) || is.null(ymin) || is.null(ymax)) {
    stop("Col-dot charts require x, y, ymin, and ymax columns.", call. = FALSE)
  }

  data <- .bdb_prepare_bar_data(data, x, group)

  x_sym <- rlang::sym(x)
  y_sym <- rlang::sym(y)
  ymin_sym <- rlang::sym(ymin)
  ymax_sym <- rlang::sym(ymax)

  if (is.null(labels)) {
    labels <- TRUE
  }

  if (is.null(group)) {
    plot <- ggplot2::ggplot(data, ggplot2::aes(x = !!x_sym, y = !!y_sym)) +
      ggplot2::geom_linerange(
        ggplot2::aes(ymin = !!ymin_sym, ymax = !!ymax_sym),
        linewidth = 0.8,
        color = .bdb_palette$ink
      ) +
      ggplot2::geom_point(
        size = 2.8,
        color = .bdb_palette$primary
      )

    if (isTRUE(labels)) {
      data$.bdb_label <- .bdb_label_values(data[[y]])
      plot <- plot +
        ggplot2::geom_text(
          data = data,
          ggplot2::aes(label = .data$.bdb_label),
          vjust = -0.55,
          size = 3.4,
          color = .bdb_palette$ink
        )
    }
  } else {
    group_sym <- rlang::sym(group)
    groups <- unique(as.character(data[[group]]))
    dodge <- ggplot2::position_dodge(width = 0.45)

    plot <- ggplot2::ggplot(data, ggplot2::aes(x = !!x_sym, y = !!y_sym, color = !!group_sym)) +
      ggplot2::geom_linerange(
        ggplot2::aes(ymin = !!ymin_sym, ymax = !!ymax_sym),
        linewidth = 0.8,
        position = dodge
      ) +
      ggplot2::geom_point(
        size = 2.8,
        position = dodge
      ) +
      ggplot2::scale_color_manual(values = .bdb_series_scale(length(groups)))

    if (isTRUE(labels)) {
      data$.bdb_label <- .bdb_label_values(data[[y]])
      plot <- plot +
        ggplot2::geom_text(
          data = data,
          ggplot2::aes(label = .data$.bdb_label, group = !!group_sym),
          position = dodge,
          vjust = -0.55,
          size = 3.1,
          color = .bdb_palette$ink
        )
    }
  }

  .bdb_apply_distribution_layout(plot, title, subtitle, x_label, y_label)
}

.bdb_build_bar_dot <- function(data, x, y, ymin, ymax, group = NULL, title, subtitle, x_label, y_label, labels = NULL) {
  if (is.null(x) || is.null(y) || is.null(ymin) || is.null(ymax)) {
    stop("Bar-dot charts require x, y, ymin, and ymax columns.", call. = FALSE)
  }

  data <- .bdb_prepare_bar_data(data, x, group)
  data[[x]] <- factor(data[[x]], levels = rev(levels(data[[x]])))

  x_sym <- rlang::sym(x)
  y_sym <- rlang::sym(y)
  ymin_sym <- rlang::sym(ymin)
  ymax_sym <- rlang::sym(ymax)

  if (is.null(labels)) {
    labels <- TRUE
  }

  if (is.null(group)) {
    plot <- ggplot2::ggplot(data, ggplot2::aes(x = !!x_sym, y = !!y_sym)) +
      ggplot2::geom_linerange(
        ggplot2::aes(ymin = !!ymin_sym, ymax = !!ymax_sym),
        linewidth = 0.8,
        color = .bdb_palette$ink
      ) +
      ggplot2::geom_point(
        size = 2.8,
        color = .bdb_palette$primary
      ) +
      ggplot2::coord_flip()

    if (isTRUE(labels)) {
      data$.bdb_label <- .bdb_label_values(data[[y]])
      plot <- plot +
        ggplot2::geom_text(
          data = data,
          ggplot2::aes(label = .data$.bdb_label),
          hjust = -0.3,
          size = 3.3,
          color = .bdb_palette$ink
        )
    }
  } else {
    group_sym <- rlang::sym(group)
    groups <- unique(as.character(data[[group]]))
    dodge <- ggplot2::position_dodge(width = 0.45)

    plot <- ggplot2::ggplot(data, ggplot2::aes(x = !!x_sym, y = !!y_sym, color = !!group_sym)) +
      ggplot2::geom_linerange(
        ggplot2::aes(ymin = !!ymin_sym, ymax = !!ymax_sym),
        linewidth = 0.8,
        position = dodge
      ) +
      ggplot2::geom_point(
        size = 2.8,
        position = dodge
      ) +
      ggplot2::scale_color_manual(values = .bdb_series_scale(length(groups))) +
      ggplot2::coord_flip()

    if (isTRUE(labels)) {
      data$.bdb_label <- .bdb_label_values(data[[y]])
      plot <- plot +
        ggplot2::geom_text(
          data = data,
          ggplot2::aes(label = .data$.bdb_label, group = !!group_sym),
          position = dodge,
          hjust = -0.3,
          size = 3.0,
          color = .bdb_palette$ink
        )
    }
  }

  .bdb_apply_distribution_layout(plot, title, subtitle, y_label, x_label)
}

.bdb_build_corr_pairs <- function(data, group = NULL, title, subtitle) {
  numeric_cols <- names(data)[vapply(data, is.numeric, logical(1))]

  if (length(numeric_cols) < 2) {
    stop("Corr-pairs charts require at least two numeric columns.", call. = FALSE)
  }

  if (!requireNamespace("GGally", quietly = TRUE)) {
    stop("Corr-pairs requires GGally. Install it with install.packages('GGally').", call. = FALSE)
  }

  pairs_data <- data[, numeric_cols, drop = FALSE]

  if (!is.null(group)) {
    pairs_data[[group]] <- as.factor(data[[group]])
    plot <- GGally::ggpairs(
      pairs_data,
      columns = seq_along(numeric_cols),
      mapping = ggplot2::aes(color = rlang::.data[[group]], fill = rlang::.data[[group]]),
      upper = list(continuous = GGally::wrap("cor", size = 6, color = .bdb_palette$steel)),
      lower = list(continuous = GGally::wrap("points", alpha = 0.55, size = 1.8)),
      diag = list(continuous = GGally::wrap("densityDiag", alpha = 0.45))
    )
  } else {
    plot <- GGally::ggpairs(
      pairs_data,
      upper = list(continuous = GGally::wrap("cor", size = 6, color = .bdb_palette$steel)),
      lower = list(continuous = GGally::wrap("points", alpha = 0.45, size = 1.8, color = .bdb_palette$primary)),
      diag = list(continuous = GGally::wrap("densityDiag", alpha = 0.45, fill = .bdb_palette$fill_primary))
    )
  }

  plot + ggplot2::labs(title = title, subtitle = subtitle)
}

.bdb_build_corr_matrix <- function(data, title, subtitle) {
  numeric_cols <- names(data)[vapply(data, is.numeric, logical(1))]

  if (length(numeric_cols) < 2) {
    stop("Corr-matrix charts require at least two numeric columns.", call. = FALSE)
  }

  corr_mat <- stats::cor(data[, numeric_cols, drop = FALSE], use = "pairwise.complete.obs")
  corr_df <- as.data.frame(as.table(corr_mat), stringsAsFactors = FALSE)
  names(corr_df) <- c("var_x", "var_y", "corr")

  corr_df$var_x <- factor(corr_df$var_x, levels = numeric_cols)
  corr_df$var_y <- factor(corr_df$var_y, levels = rev(numeric_cols))

  plot <- ggplot2::ggplot(corr_df, ggplot2::aes(x = var_x, y = var_y, fill = corr)) +
    ggplot2::geom_tile(color = "white", linewidth = 0.35) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", corr)), size = 3.8, color = .bdb_palette$ink) +
    ggplot2::scale_fill_gradient2(
      low = "#4E79A7",
      mid = "#F7F7F7",
      high = "#E15759",
      midpoint = 0,
      limits = c(-1, 1)
    )

  .bdb_apply_distribution_layout(
    plot,
    title = title,
    subtitle = subtitle,
    x_label = NULL,
    y_label = NULL
  )
}

.bdb_build_hist <- function(data, x, group = NULL, title, subtitle, x_label, y_label, bins = 30) {
  if (is.null(x)) {
    stop("Histograms require an x column.", call. = FALSE)
  }

  x_sym <- rlang::sym(x)

  if (is.null(group)) {
    plot <- ggplot2::ggplot(data, ggplot2::aes(x = !!x_sym)) +
      ggplot2::geom_histogram(
        bins = bins,
        fill = .bdb_palette$fill_primary,
        color = "white",
        linewidth = 0.2,
        alpha = 0.92
      )
  } else {
    group_sym <- rlang::sym(group)
    groups <- unique(as.character(data[[group]]))
    scale_values <- .bdb_series_scale(length(groups))

    plot <- ggplot2::ggplot(data, ggplot2::aes(x = !!x_sym, y = ggplot2::after_stat(density), fill = !!group_sym, color = !!group_sym)) +
      ggplot2::geom_histogram(
        bins = bins,
        position = "identity",
        linewidth = 0.35,
        alpha = 0.28
      ) +
      ggplot2::scale_fill_manual(values = scale_values) +
      ggplot2::scale_color_manual(values = scale_values)
  }

  if (is.null(y_label)) {
    y_label <- if (is.null(group)) "Count" else "Density"
  }

  .bdb_apply_distribution_layout(plot, title, subtitle, x_label, y_label)
}

.bdb_build_area <- function(data, x, y, group = NULL, title, subtitle, x_label, y_label) {
  if (is.null(x) || is.null(y)) {
    stop("Area charts require x and y columns.", call. = FALSE)
  }

  x_sym <- rlang::sym(x)
  y_sym <- rlang::sym(y)

  if (is.null(group)) {
    plot <- ggplot2::ggplot(data, ggplot2::aes(x = !!x_sym, y = !!y_sym)) +
      ggplot2::geom_area(fill = .bdb_palette$fill_primary, alpha = 0.78) +
      ggplot2::geom_line(color = .bdb_palette$primary, linewidth = 0.7)
  } else {
    groups <- unique(as.character(data[[group]]))
    group_sym <- rlang::sym(group)
    scale_values <- .bdb_series_scale(length(groups))
    plot <- ggplot2::ggplot(data, ggplot2::aes(x = !!x_sym, y = !!y_sym, fill = !!group_sym, color = !!group_sym)) +
      ggplot2::geom_area(alpha = 0.32, position = "stack") +
      ggplot2::geom_line(linewidth = 0.65) +
      ggplot2::scale_fill_manual(values = scale_values) +
      ggplot2::scale_color_manual(values = scale_values)
  }

  .bdb_apply_labels(plot, title, subtitle, x_label, y_label)
}

.bdb_build_box <- function(data, x, y, group = NULL, title, subtitle, x_label, y_label) {
  if (is.null(y)) {
    stop("Box-whisker charts require a y column.", call. = FALSE)
  }

  y_sym <- rlang::sym(y)

  if (is.null(x) && is.null(group)) {
    plot <- ggplot2::ggplot(data, ggplot2::aes(y = !!y_sym)) +
      ggplot2::geom_boxplot(
        width = 0.36,
        fill = .bdb_palette$fill_secondary,
        color = .bdb_palette$primary,
        linewidth = 0.45,
        outlier.alpha = 0.65,
        outlier.size = 1.6
      )
    x_label <- if (is.null(x_label)) "" else x_label
  } else {
    box_group <- if (!is.null(x)) x else group
    data <- .bdb_prepare_bar_data(data, box_group, NULL)
    group_sym <- rlang::sym(box_group)
    groups <- unique(as.character(data[[box_group]]))
    plot <- ggplot2::ggplot(data, ggplot2::aes(x = !!group_sym, y = !!y_sym, fill = !!group_sym)) +
      ggplot2::geom_boxplot(
        width = 0.54,
        linewidth = 0.45,
        outlier.alpha = 0.65,
        outlier.size = 1.6
      ) +
      ggplot2::scale_fill_manual(values = .bdb_series_scale(length(groups)))
  }

  .bdb_apply_distribution_layout(plot, title, subtitle, x_label, y_label)
}

#' Build a Consistent BDB Plot
#'
#' Creates a styled ggplot object using a consistent visual system for bar,
#' line, and scatter charts. Column arguments can be supplied as bare names
#' or strings.
#'
#' @param data A data frame.
#' @param type Chart type: "bar", "line", or "scatter".
#' @param x X-axis column.
#' @param y Y-axis column.
#' @param X Alias for x.
#' @param Y Alias for y.
#' @param time Alias for x, useful for time-series charts.
#' @param group Optional grouping column for multi-series plots.
#' @param fill Optional fill column, used for heatmaps.
#' @param ci Logical; if TRUE, line charts add a confidence interval ribbon.
#' @param ymin Lower confidence interval column.
#' @param ymax Upper confidence interval column.
#' @param title Optional plot title.
#' @param subtitle Optional subtitle.
#' @param x_label Optional x-axis label.
#' @param y_label Optional y-axis label.
#' @param intervention_time Optional treatment/reference line location.
#' @param treat Logical; if TRUE, draw a treatment/reference line.
#' @param position Bar chart position mode. Currently supports "dodge".
#' @param bins Histogram bin count.
#' @param labels Logical; if TRUE, add built-in value labels where supported.
#'
#' @return A ggplot object.
#' @export
bdb_plot <- function(
  data,
  type,
  x,
  y,
  X,
  Y,
  time,
  group = NULL,
  fill = NULL,
  ci = FALSE,
  ymin = NULL,
  ymax = NULL,
  title = NULL,
  subtitle = NULL,
  x_label = NULL,
  y_label = NULL,
  intervention_time = NULL,
  treat = FALSE,
  position = "dodge",
  bins = 30,
  labels = NULL
) {
  if (missing(data) || !is.data.frame(data)) {
    stop("data must be a data.frame.", call. = FALSE)
  }

  if (missing(type)) {
    stop("type is required.", call. = FALSE)
  }

  chart_type <- .bdb_normalize_type(type)
  if (!chart_type %in% c("hist", "bar", "stacked", "col", "grouped", "col-dot", "bar-dot", "line", "multiline", "scatter", "scatter-reg", "area", "heatmap", "corr-matrix", "corr-pairs", "box-whiskers")) {
    stop("Unsupported type. Use one of: 'hist', 'bar', 'stacked', 'col', 'grouped', 'col-dot', 'bar-dot', 'line', 'multiline', 'scatter', 'scatter-reg', 'area', 'heatmap', 'corr-matrix', 'corr-pairs', 'box-whiskers'.", call. = FALSE)
  }

  x_expr <- if (!missing(x)) substitute(x) else if (!missing(X)) substitute(X) else if (!missing(time)) substitute(time) else NULL
  y_expr <- if (!missing(y)) substitute(y) else if (!missing(Y)) substitute(Y) else NULL
  group_expr <- if (!missing(group)) substitute(group) else NULL
  fill_expr <- if (!missing(fill)) substitute(fill) else NULL
  ymin_expr <- if (!missing(ymin)) substitute(ymin) else NULL
  ymax_expr <- if (!missing(ymax)) substitute(ymax) else NULL

  x_col <- if (!is.null(x_expr)) .bdb_resolve_col(data, x_expr, "x") else NULL
  y_col <- if (!is.null(y_expr)) .bdb_resolve_col(data, y_expr, "y") else NULL
  group_col <- if (!is.null(group_expr)) .bdb_resolve_col(data, group_expr, "group") else NULL
  fill_col <- if (!is.null(fill_expr)) .bdb_resolve_col(data, fill_expr, "fill") else NULL
  ymin_col <- if (!is.null(ymin_expr)) .bdb_resolve_col(data, ymin_expr, "ymin") else NULL
  ymax_col <- if (!is.null(ymax_expr)) .bdb_resolve_col(data, ymax_expr, "ymax") else NULL

  inferred <- .bdb_guess_mapping(
    data = data,
    type = chart_type,
    x_col = x_col,
    y_col = y_col,
    group_col = group_col,
    fill_col = fill_col,
    ymin_col = ymin_col,
    ymax_col = ymax_col
  )

  x_col <- inferred$x
  y_col <- inferred$y
  group_col <- inferred$group
  fill_col <- inferred$fill
  ymin_col <- inferred$ymin
  ymax_col <- inferred$ymax

  if (is.null(title)) {
    title <- .bdb_default_title(chart_type)
  }

  if (chart_type == "line" && !isTRUE(ci) && !is.null(ymin_col) && !is.null(ymax_col)) {
    ci <- TRUE
  }

  if (is.null(x_label) && !is.null(x_col)) {
    x_label <- x_col
  }

  if (is.null(y_label) && !is.null(y_col)) {
    y_label <- y_col
  }

  if (chart_type %in% c("bar", "col")) {
    return(.bdb_build_bar(data, x_col, y_col, group_col, title, subtitle, x_label, y_label, position, labels = labels))
  }

  if (chart_type == "grouped") {
    return(.bdb_build_bar(data, x_col, y_col, group_col, title, subtitle, x_label, y_label, position = "dodge", labels = labels))
  }

  if (chart_type == "stacked") {
    return(.bdb_build_bar(data, x_col, y_col, group_col, title, subtitle, x_label, y_label, position = "stack", labels = labels))
  }

  if (chart_type == "hist") {
    return(.bdb_build_hist(data, x_col, group_col, title, subtitle, x_label, y_label, bins = bins))
  }

  if (chart_type == "col-dot") {
    return(.bdb_build_col_dot(data, x_col, y_col, ymin_col, ymax_col, group_col, title, subtitle, x_label, y_label, labels = labels))
  }

  if (chart_type == "bar-dot") {
    return(.bdb_build_bar_dot(data, x_col, y_col, ymin_col, ymax_col, group_col, title, subtitle, x_label, y_label, labels = labels))
  }

  if (chart_type == "line") {
    return(
      .bdb_build_line(
        data = data,
        x = x_col,
        y = y_col,
        group = group_col,
        ci = ci,
        ymin = ymin_col,
        ymax = ymax_col,
        title = title,
        subtitle = subtitle,
        x_label = x_label,
        y_label = y_label,
        intervention_time = intervention_time,
        show_treatment = treat
      )
    )
  }

  if (chart_type == "multiline") {
    if (is.null(group_col)) {
      stop("Multiline charts require group = ...", call. = FALSE)
    }

    return(
      .bdb_build_line(
        data = data,
        x = x_col,
        y = y_col,
        group = group_col,
        ci = FALSE,
        ymin = ymin_col,
        ymax = ymax_col,
        title = title,
        subtitle = subtitle,
        x_label = x_label,
        y_label = y_label,
        intervention_time = intervention_time,
        show_treatment = treat
      )
    )
  }

  if (chart_type == "scatter-reg") {
    return(.bdb_build_scatter_reg(data, x_col, y_col, group_col, title, subtitle, x_label, y_label))
  }

  if (chart_type == "area") {
    return(.bdb_build_area(data, x_col, y_col, group_col, title, subtitle, x_label, y_label))
  }

  if (chart_type == "heatmap") {
    return(.bdb_build_heatmap(data, x_col, y_col, fill_col, title, subtitle, x_label, y_label))
  }

  if (chart_type == "corr-matrix") {
    return(.bdb_build_corr_matrix(data, title, subtitle))
  }

  if (chart_type == "corr-pairs") {
    return(.bdb_build_corr_pairs(data, group_col, title, subtitle))
  }

  if (chart_type == "box-whiskers") {
    return(.bdb_build_box(data, x_col, y_col, group_col, title, subtitle, x_label, y_label))
  }

  .bdb_build_scatter(data, x_col, y_col, group_col, title, subtitle, x_label, y_label)
}

#' Arrange Multiple BDB Plots
#'
#' Combines multiple ggplot objects into a grid layout. Uses patchwork when
#' available; otherwise it draws the plots directly with grid.
#'
#' @param ... ggplot objects.
#' @param plots Optional list of ggplot objects.
#' @param ncol Number of columns.
#' @param nrow Number of rows.
#' @param collect_legend Logical; if TRUE, combine plot legends into one shared legend.
#' @param compact Logical; if TRUE, reduce text and legend sizing for multi-panel layouts.
#'
#' @return A patchwork object when patchwork is installed; otherwise invisible(NULL)
#'   after drawing the grid.
#' @export
bdb_multiplot <- function(..., plots = NULL, ncol = 2, nrow = NULL, collect_legend = TRUE, compact = TRUE) {
  plot_list <- c(list(...), plots)
  plot_list <- Filter(Negate(is.null), plot_list)

  if (length(plot_list) == 0) {
    stop("Provide at least one plot to bdb_multiplot().", call. = FALSE)
  }

  if (requireNamespace("patchwork", quietly = TRUE)) {
    compact_theme <- ggplot2::theme(
      plot.title = ggplot2::element_text(size = 12, margin = ggplot2::margin(b = 6)),
      plot.subtitle = ggplot2::element_text(size = 8.5, margin = ggplot2::margin(b = 5)),
      axis.title.x = ggplot2::element_text(size = 10),
      axis.title.y = ggplot2::element_text(size = 10),
      axis.text = ggplot2::element_text(size = 8.5),
      legend.text = ggplot2::element_text(size = 8),
      legend.key.width = grid::unit(0.7, "cm"),
      legend.spacing.x = grid::unit(0.2, "cm"),
      plot.margin = ggplot2::margin(8, 8, 10, 8)
    )

    patch <- patchwork::wrap_plots(
      plot_list,
      ncol = ncol,
      nrow = nrow,
      guides = if (isTRUE(collect_legend)) "collect" else "keep"
    )

    if (isTRUE(compact)) {
      patch <- patch & compact_theme
    }

    if (isTRUE(collect_legend)) {
      patch <- patch & ggplot2::theme(
        legend.position = "bottom",
        legend.text = ggplot2::element_text(size = if (isTRUE(compact)) 7.5 else 9),
        legend.key.width = grid::unit(if (isTRUE(compact)) 0.65 else 0.9, "cm"),
        legend.spacing.x = grid::unit(if (isTRUE(compact)) 0.15 else 0.3, "cm")
      )
    }

    return(patch)
  }

  if (is.null(nrow)) {
    nrow <- ceiling(length(plot_list) / ncol)
  }

  grid::grid.newpage()
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(nrow, ncol)))

  for (i in seq_along(plot_list)) {
    row <- ceiling(i / ncol)
    col <- ((i - 1) %% ncol) + 1
    print(plot_list[[i]], vp = grid::viewport(layout.pos.row = row, layout.pos.col = col))
  }

  invisible(NULL)
}

.bdb_forward_plot <- function(type, data, ...) {
  bdb_plot(data = data, type = type, ...)
}

#' Wrapper for histogram charts.
#' @param data A data frame.
#' @param ... Arguments forwarded to bdb_plot().
#' @export
bdb_plot_hist <- function(data, ...) .bdb_forward_plot("hist", data, ...)

#' Wrapper for simple bar charts.
#' @param data A data frame.
#' @param ... Arguments forwarded to bdb_plot().
#' @export
bdb_plot_bar <- function(data, ...) .bdb_forward_plot("bar", data, ...)

#' Wrapper for grouped column charts.
#' @param data A data frame.
#' @param ... Arguments forwarded to bdb_plot().
#' @export
bdb_plot_grouped <- function(data, ...) .bdb_forward_plot("grouped", data, ...)

#' Wrapper for stacked bar charts.
#' @param data A data frame.
#' @param ... Arguments forwarded to bdb_plot().
#' @export
bdb_plot_stacked <- function(data, ...) .bdb_forward_plot("stacked", data, ...)

#' Wrapper for column charts.
#' @param data A data frame.
#' @param ... Arguments forwarded to bdb_plot().
#' @export
bdb_plot_col <- function(data, ...) .bdb_forward_plot("col", data, ...)

#' Wrapper for scatter charts.
#' @param data A data frame.
#' @param ... Arguments forwarded to bdb_plot().
#' @export
bdb_plot_scatter <- function(data, ...) .bdb_forward_plot("scatter", data, ...)

#' Wrapper for scatter charts with regression.
#' @param data A data frame.
#' @param ... Arguments forwarded to bdb_plot().
#' @export
bdb_plot_scatter_reg <- function(data, ...) .bdb_forward_plot("scatter-reg", data, ...)

#' Wrapper for area charts.
#' @param data A data frame.
#' @param ... Arguments forwarded to bdb_plot().
#' @export
bdb_plot_area <- function(data, ...) .bdb_forward_plot("area", data, ...)

#' Wrapper for box-and-whisker charts.
#' @param data A data frame.
#' @param ... Arguments forwarded to bdb_plot().
#' @export
bdb_plot_box_whiskers <- function(data, ...) .bdb_forward_plot("box-whiskers", data, ...)

#' Wrapper for line charts.
#' @param data A data frame.
#' @param ... Arguments forwarded to bdb_plot().
#' @export
bdb_plot_line <- function(data, ...) .bdb_forward_plot("line", data, ...)

#' Wrapper for multi-line charts.
#' @param data A data frame.
#' @param ... Arguments forwarded to bdb_plot().
#' @export
bdb_plot_multiline <- function(data, ...) .bdb_forward_plot("multiline", data, ...)

#' Wrapper for heatmaps.
#' @param data A data frame.
#' @param ... Arguments forwarded to bdb_plot().
#' @export
bdb_plot_heatmap <- function(data, ...) .bdb_forward_plot("heatmap", data, ...)

#' Wrapper for column dot plots.
#' @param data A data frame.
#' @param ... Arguments forwarded to bdb_plot().
#' @export
bdb_plot_col_dot <- function(data, ...) .bdb_forward_plot("col-dot", data, ...)

#' Wrapper for bar dot plots.
#' @param data A data frame.
#' @param ... Arguments forwarded to bdb_plot().
#' @export
bdb_plot_bar_dot <- function(data, ...) .bdb_forward_plot("bar-dot", data, ...)

#' Wrapper for correlation matrices.
#' @param data A data frame.
#' @param ... Arguments forwarded to bdb_plot().
#' @export
bdb_plot_corr_matrix <- function(data, ...) .bdb_forward_plot("corr-matrix", data, ...)

#' Wrapper for correlation pairs plots.
#' @param data A data frame.
#' @param ... Arguments forwarded to bdb_plot().
#' @export
bdb_plot_corr_pairs <- function(data, ...) .bdb_forward_plot("corr-pairs", data, ...)
