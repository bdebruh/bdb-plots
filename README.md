# bdbplots

`bdbplots` is a small R plotting library for fast, consistent charts.

It is built for evaluation, synth control, survey reporting, and general analysis work.

The goal is simple:

- use one function style across many chart types
- keep the visual style consistent
- make common charts fast to produce

## What This Package Does

`bdbplots` gives you:

- a shared visual style
- wrapper functions for common chart types
- one main plotting engine
- a multi-chart layout helper

You can use the main function:

```r
bdb_plot(data, "bar", x = category, y = value)
```

Or you can use chart-specific wrappers:

```r
bdb_plot_bar(data, x = category, y = value)
bdb_plot_line(data, time = year, y = outcome)
```

## Supported Chart Types

- histogram
- grouped histogram
- bar chart
- grouped column chart
- stacked bar chart
- column chart
- scatter plot
- scatter plot with regression line
- area chart
- box-and-whisker plot
- line chart
- multi-line chart
- heatmap
- column dot plot with confidence intervals
- bar dot plot with confidence intervals
- correlation matrix
- correlation pairs plot
- multi-chart layouts

## Install

From the project folder:

```r
setwd("c:/path/to/bdbplots")
source("install_bdbplots_local.R")
```

Then load the package:

```r
.libPaths(c(file.path(getwd(), "_local_r_libs"), .libPaths()))
library(bdbplots)
```

## Main Functions

### One General Function

Use `bdb_plot()` when you want one common interface:

```r
bdb_plot(data, "line", time = year, y = outcome)
```

### Easy Wrapper Functions

Use wrappers when you want a simpler call:

```r
bdb_plot_hist(data, x = value)
bdb_plot_bar(data, x = category, y = value)
bdb_plot_grouped(data, x = year, y = amount, group = segment)
bdb_plot_stacked(data, x = year, y = amount, group = segment)
bdb_plot_col(data, x = category, y = value)
bdb_plot_scatter(data, x = xvar, y = yvar)
bdb_plot_scatter_reg(data, x = xvar, y = yvar)
bdb_plot_area(data, x = year, y = value)
bdb_plot_box_whiskers(data, x = group, y = value)
bdb_plot_line(data, time = year, y = outcome)
bdb_plot_multiline(data, time = year, y = outcome, group = series)
bdb_plot_heatmap(data, x = xvar, y = yvar, fill = value)
bdb_plot_col_dot(data, x = time, y = est, ymin = lo, ymax = hi)
bdb_plot_bar_dot(data, x = item, y = est, ymin = lo, ymax = hi)
bdb_plot_corr_matrix(data)
bdb_plot_corr_pairs(data)
```

## Treatment Marker

Line and multi-line charts can show a treatment marker.

Example:

```r
bdb_plot_line(
  data,
  time = year,
  y = outcome,
  treat = TRUE,
  intervention_time = 2021.5
)
```

If you do not set `treat = TRUE`, the line is not drawn.

## Multi-Chart Layouts

Use `bdb_multiplot()` to place multiple charts in one figure.

Example:

```r
p1 <- bdb_plot_bar(data1, x = category, y = value)
p2 <- bdb_plot_line(data2, time = year, y = outcome)
p3 <- bdb_plot_hist(data3, x = value)

bdb_multiplot(p1, p2, p3, ncol = 2)
```

## Dependencies

Required packages:

- `ggplot2`
- `rlang`

Optional packages:

- `GGally` for the full correlation pairs plot
- `patchwork` for improved multi-chart layouts

The local install script will try to install these for you.

## Files In This Repository

- [R/bdb-plots.R](R/bdb-plots.R): main library code
- [DESCRIPTION](DESCRIPTION): package metadata
- [NAMESPACE](NAMESPACE): exported functions
- [install_bdbplots_local.R](install_bdbplots_local.R): local installer
- [demo_all_bdb_charts.R](demo_all_bdb_charts.R): full demo script

## Current Status

This package is under active development.

The main chart system is in place, and the wrapper functions are available.

Next steps may include:

- better automatic column detection
- stronger legend consistency across plots
- more synth-control-specific chart families
- more examples and tests
