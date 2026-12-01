# Population maps for several time windows with shared legends

Draws one
[`population_plot()`](https://nikita-jaya.github.io/disasterMaps/reference/population_plot.md)
map per time window and lays them out together. Every panel uses the
same fill limits, so the colours mean the same thing in every panel. The
legends are drawn once for the whole figure, not once per panel.

## Usage

``` r
population_plot_multi(
  plot_ds,
  plot_hour,
  tzone,
  metric = c("difference", "crisis", "zscore"),
  plot_titles = NULL,
  lon_limits = NULL,
  lat_limits = NULL,
  fill_limits = NULL,
  ncol = NULL,
  nrow = NULL,
  legend_position = "bottom",
  ...
)
```

## Arguments

- plot_ds:

  Vector of dates (`ds` values in `tiles_3857`).

- plot_hour:

  Vector of hours (`hour` values in `tiles_3857`), the same length as
  `plot_ds` or length 1.

- tzone:

  Time zone used to format the default panel titles.

- metric:

  Fill metric: `"difference"`, `"crisis"` or `"zscore"`.

- plot_titles:

  Optional character vector with one title per panel. Defaults to the
  formatted date and time of each window.

- lon_limits, lat_limits:

  Optional `c(min, max)` longitude/latitude bounds, applied to every
  panel and to the shared fill limits.

- fill_limits:

  Optional `c(min, max)` fill limits. By default they span the values of
  `metric` across all the requested windows (inside the bounds, if
  given). Ignored for `"zscore"`, which always uses `c(-4, 4)`.

- ncol, nrow:

  Grid layout, passed to
  [`patchwork::wrap_plots()`](https://patchwork.data-imaginist.com/reference/wrap_plots.html).

- legend_position:

  Where to put the shared legend.

- ...:

  Other
  [`population_plot()`](https://nikita-jaya.github.io/disasterMaps/reference/population_plot.md)
  arguments (e.g. `zoom`, `labels`, `highway_detail`, `disaster_type`,
  `start_date`, `end_date`), applied to every panel. With
  `disaster_type = "earthquake"` (and both bounds given), the
  earthquakes are downloaded once and every panel uses the same
  magnitude range, so the panels share one "Magnitude" legend. Pass
  `earthquakes` (from
  [`fetch_earthquakes()`](https://nikita-jaya.github.io/disasterMaps/reference/fetch_earthquakes.md))
  or `disaster_limits` to set them yourself.

## Value

A patchwork object, which can be printed or saved with
[`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html).

## Details

Window `i` is `plot_ds[i]` at `plot_hour[i]`. If one of the two
arguments has length 1, it is reused for every window. For example, pass
one date and several hours to compare times on the same day.

Reads the global `tiles_3857`, as
[`population_plot()`](https://nikita-jaya.github.io/disasterMaps/reference/population_plot.md)
does.

## Examples

``` r
if (FALSE) { # \dontrun{
population_plot_multi(
  plot_ds   = c("2025-01-07", "2025-01-08", "2025-01-09"),
  plot_hour = c("1600", "0800", "1600"),
  tzone = "America/Los_Angeles",
  metric = "difference",
  lon_limits = c(-119, -117.5),
  lat_limits = c(33.6, 34.6),
  ncol = 3
)
} # }
```
