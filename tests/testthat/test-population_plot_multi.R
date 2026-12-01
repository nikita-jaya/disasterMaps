# Small fake tiles_3857: 2 tiles x 3 windows, in EPSG:3857
make_fake_tiles <- function() {
  square <- function(x0, y0) {
    sf::st_polygon(list(matrix(
      c(x0, y0, x0 + 1000, y0, x0 + 1000, y0 + 1000, x0, y0 + 1000, x0, y0),
      ncol = 2, byrow = TRUE
    )))
  }
  windows <- data.frame(
    ds   = as.Date(c("2025-01-07", "2025-01-08", "2025-01-08")),
    hour = c("1600", "0800", "1600")
  )
  df <- do.call(rbind, lapply(seq_len(nrow(windows)), function(i) {
    data.frame(
      ds = windows$ds[i],
      hour = windows$hour[i],
      longitude = c(-118, -117.9),
      latitude = c(34, 34),
      # window i has values -i*10 and i*20, so each window has its own range
      `Difference between baseline and crisis` = c(-10 * i, 20 * i),
      `# Users During Crisis` = c(0, 100 * i),
      check.names = FALSE
    )
  }))
  geoms <- do.call(sf::st_sfc, c(
    rep(list(square(0, 0), square(2000, 0)), nrow(windows)),
    list(crs = 3857)
  ))
  sf::st_sf(df, geometry = geoms)
}

fill_limits_of <- function(p) p$scales$get_scales("fill")$limits

test_that("panels share one fill scale spanning every window", {
  assign("tiles_3857", make_fake_tiles(), envir = globalenv())
  withr::defer(rm("tiles_3857", envir = globalenv()))

  p <- population_plot_multi(
    plot_ds = as.Date(c("2025-01-07", "2025-01-08")),
    plot_hour = c("1600", "1600"),
    tzone = "UTC",
    plot_titles = c("a", "b")
  )

  expect_s3_class(p, "patchwork")
  expect_equal(length(p), 2)
  # windows 1 and 3 only: range(-10, 20, -30, 60)
  expect_equal(fill_limits_of(p[[1]]), c(-30, 60))
  expect_equal(fill_limits_of(p[[2]]), c(-30, 60))
  expect_equal(p[[1]]$labels$title, "a")
  expect_equal(p[[2]]$labels$title, "b")
})

test_that("a length-1 date is recycled across hours", {
  assign("tiles_3857", make_fake_tiles(), envir = globalenv())
  withr::defer(rm("tiles_3857", envir = globalenv()))

  p <- population_plot_multi(
    plot_ds = as.Date("2025-01-08"),
    plot_hour = c("0800", "1600"),
    tzone = "UTC",
    metric = "crisis",
    plot_titles = c("morning", "evening")
  )

  # zeros are dropped for the log10 crisis scale: range(200, 300). ggplot
  # stores the limits of a log10 scale already transformed.
  expect_equal(fill_limits_of(p[[1]]), log10(c(200, 300)))
  expect_equal(fill_limits_of(p[[2]]), log10(c(200, 300)))
})

test_that("explicit fill_limits win", {
  assign("tiles_3857", make_fake_tiles(), envir = globalenv())
  withr::defer(rm("tiles_3857", envir = globalenv()))

  p <- population_plot_multi(
    plot_ds = as.Date(c("2025-01-07", "2025-01-08")),
    plot_hour = c("1600", "0800"),
    tzone = "UTC",
    plot_titles = c("a", "b"),
    fill_limits = c(-100, 100)
  )
  expect_equal(fill_limits_of(p[[2]]), c(-100, 100))
})

test_that("earthquakes are fetched once and share one magnitude scale", {
  assign("tiles_3857", make_fake_tiles(), envir = globalenv())
  withr::defer(rm("tiles_3857", envir = globalenv()))

  fake_eq <- sf::st_sf(
    mag = c(3, 5.5),
    eq_order = c("A", "B"),
    geometry = sf::st_sfc(sf::st_point(c(500, 500)), sf::st_point(c(2500, 500)),
                          crs = 3857)
  )
  n_fetches <- 0
  local_mocked_bindings(
    fetch_earthquakes = function(...) {
      n_fetches <<- n_fetches + 1
      fake_eq
    },
    get_tiles = function(...) NULL  # no basemap download
  )

  p <- population_plot_multi(
    plot_ds = as.Date(c("2025-01-07", "2025-01-08", "2025-01-08")),
    plot_hour = c("1600", "0800", "1600"),
    tzone = "UTC",
    plot_titles = c("a", "b", "c"),
    lon_limits = c(-119, -117),
    lat_limits = c(33, 35),
    disaster_type = "earthquake",
    start_date = "2025-01-01",
    end_date = "2025-01-10"
  )

  expect_equal(n_fetches, 1)
  for (i in 1:3) {
    expect_equal(p[[i]]$scales$get_scales("colour")$limits, c(3, 5.5))
  }
})

test_that("mismatched lengths are rejected", {
  assign("tiles_3857", make_fake_tiles(), envir = globalenv())
  withr::defer(rm("tiles_3857", envir = globalenv()))

  expect_error(
    population_plot_multi(
      plot_ds = as.Date(c("2025-01-07", "2025-01-08")),
      plot_hour = c("1600", "0800", "1600"),
      tzone = "UTC"
    ),
    "same length"
  )
  expect_error(
    population_plot_multi(
      plot_ds = as.Date("2025-01-08"),
      plot_hour = c("0800", "1600"),
      tzone = "UTC",
      plot_titles = "only one"
    ),
    "plot_titles"
  )
})
