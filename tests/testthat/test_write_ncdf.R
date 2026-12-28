test_that("write_ncdf writes resampled multi-variable NetCDF files", {
  skip_if_not_installed("FNN")

  dates <- as.POSIXct(c("2020-01-01", "2020-01-08"), tz = "UTC")
  arr1 <- array(as.numeric(seq_len(4 * 5 * 2)), dim = c(x = 4, y = 5, ocean_time = 2))
  arr2 <- arr1 * 10
  s <- stars::st_as_stars(list(temp = arr1, salt = arr2))
  s <- stars::st_set_dimensions(s, 1, offset = -170, delta = 0.5, names = "x")
  s <- stars::st_set_dimensions(s, 2, offset = 58, delta = 0.5, names = "y")
  s <- stars::st_set_dimensions(s, 3, values = dates, names = "ocean_time")
  s <- stars::st_set_dimensions(s, xy = c("x", "y"))
  sf::st_crs(s) <- sf::st_crs(4326)

  tmp <- tempfile(fileext = ".nc")
  on.exit(unlink(tmp), add = TRUE)

  suppressMessages(write_ncdf(s, tmp, type = "resampled", cellsize = 50000))
  expect_true(file.exists(tmp))

  nc <- ncdf4::nc_open(tmp)
  on.exit(ncdf4::nc_close(nc), add = TRUE, after = FALSE)

  expect_setequal(names(nc$var), c("temp", "salt", "transverse_mercator"))
  expect_setequal(names(nc$dim), c("x", "y", "time"))
  expect_equal(
    as.numeric(nc$dim$time$vals),
    as.numeric(as.Date(dates) - as.Date("1970-01-01"))
  )

  temp_vals <- ncdf4::ncvar_get(nc, "temp")
  salt_vals <- ncdf4::ncvar_get(nc, "salt")
  expect_equal(dim(temp_vals)[3], 2L)
  expect_equal(salt_vals, temp_vals * 10)
  expect_equal(ncdf4::ncatt_get(nc, "x", "long_name")$value, "UTM zone 2 eastings")
  expect_equal(ncdf4::ncatt_get(nc, "y", "long_name")$value, "UTM zone 2 northings")
  expect_equal(ncdf4::ncatt_get(nc, "temp", "grid_mapping")$value, "transverse_mercator")
  expect_equal(ncdf4::ncatt_get(nc, "transverse_mercator", "false_easting")$value, 500000)
  expect_equal(ncdf4::ncatt_get(nc, 0, "Conventions")$value, "CF-1.5")

  gt <- as.numeric(strsplit(ncdf4::ncatt_get(nc, "transverse_mercator", "GeoTransform")$value, " ")[[1]])
  expect_equal(gt[c(2, 3, 5, 6)], c(50000, 0, 0, -50000))
  expect_equal(gt[1] + gt[2] / 2, nc$dim$x$vals[1], tolerance = 1e-6)
  expect_equal(gt[4] + gt[6] / 2, nc$dim$y$vals[1], tolerance = 1e-6)

  r_gdal <- suppressWarnings(suppressMessages(stars::read_stars(tmp, sub = "temp", quiet = TRUE)))
  expect_equal(sf::st_crs(r_gdal)$epsg, 32602L)
  expect_equal(as.numeric(stars::st_dimensions(r_gdal)$x$delta), 50000)
  expect_equal(as.numeric(stars::st_dimensions(r_gdal)$y$delta), -50000)
})

test_that("write_ncdf writes native Bering10K NetCDF files", {
  dates <- as.POSIXct(c("2020-01-01", "2020-01-08"), tz = "UTC")
  arr <- array(as.numeric(seq_len(182 * 258 * 2)), dim = c(xi_rho = 182, eta_rho = 258, ocean_time = 2))
  s <- stars::st_as_stars(list(temp = arr))
  s <- stars::st_set_dimensions(s, 1, offset = -175, delta = 0.05, names = "xi_rho")
  s <- stars::st_set_dimensions(s, 2, offset = 55, delta = 0.05, names = "eta_rho")
  s <- stars::st_set_dimensions(s, 3, values = dates, names = "ocean_time")
  s <- stars::st_set_dimensions(s, xy = c("xi_rho", "eta_rho"))
  sf::st_crs(s) <- sf::st_crs(4326)

  tmp <- tempfile(fileext = ".nc")
  on.exit(unlink(tmp), add = TRUE)

  write_ncdf(s, tmp, type = "native")
  expect_true(file.exists(tmp))

  nc <- ncdf4::nc_open(tmp)
  on.exit(ncdf4::nc_close(nc), add = TRUE, after = FALSE)

  expect_setequal(names(nc$var), c("temp", "lon_rho", "lat_rho"))
  expect_equal(nc$dim$xi_rho$len, 182L)
  expect_equal(nc$dim$eta_rho$len, 258L)
  expect_equal(nc$dim$ocean_time$len, 2L)
  expect_equal(
    as.numeric(nc$dim$ocean_time$vals),
    as.numeric(as.Date(dates) - as.Date("1970-01-01"))
  )

  temp_vals <- ncdf4::ncvar_get(nc, "temp")
  expect_equal(dim(temp_vals), c(182L, 258L, 2L))
  expect_equal(temp_vals, arr, ignore_attr = TRUE)
  lon_rho <- ncdf4::ncvar_get(nc, "lon_rho")
  lat_rho <- ncdf4::ncvar_get(nc, "lat_rho")
  expect_equal(dim(lon_rho), c(182L, 258L))
  expect_true(all(lon_rho >= 0 & lon_rho <= 360))
  expect_true(all(lat_rho >= 55 & lat_rho <= 68))
})
