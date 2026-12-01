# Title

Title

## Usage

``` r
population_plot(
  plot_ds,
  plot_hour,
  tzone,
  metric = c("difference", "crisis", "zscore"),
  title = TRUE,
  plot_title = NULL,
  lon_limits = NULL,
  lat_limits = NULL,
  zoom = 9,
  fill_limits = NULL,
  labels = NULL,
  label_angles = NULL,
  highway_detail = c("none", "major", "secondary", "all"),
  disaster_type = NULL,
  disaster_limits = NULL,
  start_date = NULL,
  end_date = NULL,
  min_magnitude = 2.5,
  earthquakes = NULL
)
```

## Arguments

- earthquakes:

  Optional earthquakes already downloaded with
  [`fetch_earthquakes()`](https://nikita-jaya.github.io/disasterMaps/reference/fetch_earthquakes.md),
  used instead of querying USGS when `disaster_type = "earthquake"`.
