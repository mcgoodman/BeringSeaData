make_weekly_stars <- function(dates, values_by_time, var = "temp") {
  n_t <- length(dates)
  arr <- array(rep(values_by_time, each = 6), dim = c(x = 2, y = 3, ocean_time = n_t))
  s <- stars::st_as_stars(arr)
  s <- stars::st_set_dimensions(s, 1, offset = -170, delta = 1, names = "x")
  s <- stars::st_set_dimensions(s, 2, offset = 58, delta = 1, names = "y")
  s <- stars::st_set_dimensions(s, 3, values = dates, names = "ocean_time")
  s <- stars::st_set_dimensions(s, xy = c("x", "y"))
  sf::st_crs(s) <- sf::st_crs(4326)
  stats::setNames(s, var)
}

test_that("weight_weeks computes 52-week climatologies, subsets years, and preserves units", {
  dates <- seq(as.POSIXct("2020-01-01", tz = "UTC"), as.POSIXct("2021-12-31", tz = "UTC"), by = "7 days")
  vals <- ifelse(lubridate::year(dates) == 2020, 10, 20)
  s <- make_weekly_stars(dates, vals)

  ww_all <- weight_weeks(s)
  expect_s3_class(ww_all, "stars")
  expect_equal(dim(ww_all), c(x = 2, y = 3, week = 52))
  expect_equal(names(ww_all), "temp")
  expect_equal(stars::st_get_dimension_values(ww_all, "week"), 1:52)
  expect_false(anyNA(ww_all[[1]]))
  # Interior weeks blend 2020 (10) and 2021 (20) evenly to 15
  expect_equal(mean(ww_all[[1]][, , 10:40]), 15, tolerance = 1e-6)

  ww_2020 <- weight_weeks(s, start = 2020, end = 2020)
  ww_2021 <- weight_weeks(s, start = 2021, end = 2021)
  expect_equal(unique(as.numeric(ww_2020[[1]])), 10)
  expect_equal(unique(as.numeric(ww_2021[[1]])), 20)

  # Units attribute is preserved
  s_units <- s
  units(s_units[["temp"]]) <- "degree_C"
  ww_units <- weight_weeks(s_units)
  expect_s3_class(ww_units[["temp"]], "units")
  expect_equal(units(ww_units[["temp"]]), units(s_units[["temp"]]))

  # Non-integer year bounds error
  expect_error(weight_weeks(s, start = 2020.5), "start should be an integer year")
  expect_error(weight_weeks(s, end = 2021.2), "end should be an integer year")
})

test_that("delta_correct applies weekly anomalies and clamps bounds", {
  # Include January and December dates to exercise year-boundary week wrapping
  dates <- seq(as.POSIXct("2020-01-01", tz = "UTC"), as.POSIXct("2020-12-31", tz = "UTC"), by = "7 days")
  vals <- seq_along(dates)
  s <- make_weekly_stars(dates, vals)

  ww <- weight_weeks(s)
  hindcast <- ww + 2.5
  historical <- ww

  dc <- delta_correct(s, hindcast = hindcast, historical = historical)
  expect_s3_class(dc, "stars")
  expect_equal(dim(dc), dim(s))
  expect_equal(names(dc), "temp")
  expect_equal(stars::st_get_dimension_values(dc, "ocean_time"), as.Date(dates))
  expect_equal(as.numeric(dc[[1]]), as.numeric(s[[1]]) + 2.5)

  dc_lower <- delta_correct(s, hindcast = hindcast, historical = historical, lower = 10)
  expect_equal(min(dc_lower[[1]]), 10)
  expect_equal(max(dc_lower[[1]]), max(vals) + 2.5)

  dc_both <- delta_correct(s, hindcast = hindcast, historical = historical, lower = 10, upper = 30)
  expect_equal(range(dc_both[[1]]), c(10, 30))
})
