test_that("get_ebs_shapefile returns sf objects for all region and type options", {
  ebs_boundary <- get_ebs_shapefile("EBS", "boundary")
  ebs_grid <- get_ebs_shapefile("EBS", "grid")
  sebs_boundary <- get_ebs_shapefile("SEBS", "boundary")
  sebs_grid <- get_ebs_shapefile("SEBS", "grid")

  expect_s3_class(ebs_boundary, "sf")
  expect_s3_class(ebs_grid, "sf")
  expect_s3_class(sebs_boundary, "sf")
  expect_s3_class(sebs_grid, "sf")

  expect_equal(nrow(ebs_boundary), 1L)
  expect_equal(nrow(sebs_boundary), 1L)
  expect_gt(nrow(ebs_grid), nrow(sebs_grid))
  expect_error(get_ebs_shapefile("NBS"))
})

test_that("get_ak_coast returns sf objects for medium and high resolution", {
  utils::capture.output({
    coast_med <- get_ak_coast("medium")
    coast_high <- get_ak_coast("high")
  })

  expect_s3_class(coast_med, "sf")
  expect_s3_class(coast_high, "sf")
  expect_gt(nrow(coast_med), 0L)
  expect_gt(nrow(coast_high), 0L)
  expect_false(is.na(sf::st_crs(coast_med)))
  expect_error(get_ak_coast("low"))
})

test_that("get_bathymetry returns depth stars raster", {
  bathy_default <- get_bathymetry()
  bathy_ebs <- get_bathymetry("EBS")
  bathy_full <- get_bathymetry("full")
  db_surf <- suppressWarnings(suppressMessages(get_sediment("dbSEABED", "surface")))

  expect_s3_class(bathy_default, "stars")
  expect_s3_class(bathy_ebs, "stars")
  expect_s3_class(bathy_full, "stars")
  expect_equal(names(bathy_default), "depth_m")
  expect_equal(names(bathy_full), "depth_m")
  expect_equal(length(dim(bathy_default)), 2L)
  expect_equal(length(dim(bathy_full)), 2L)
  expect_equal(unname(dim(bathy_full)), c(2637L, 2308L))
  expect_equal(bathy_default, bathy_ebs)
  expect_equal(sf::st_crs(bathy_ebs)$epsg, 4326L)
  expect_true(sf::st_crs(bathy_full) == sf::st_crs(db_surf))
  expect_error(get_bathymetry("NBS"))
})

test_that("get_sediment returns surfaces and points for dbSEABED and EBSSED", {
  db_surf <- suppressWarnings(suppressMessages(get_sediment("dbSEABED", "surface")))
  db_krige <- suppressWarnings(suppressMessages(get_sediment("dbSEABED", "surface", surface_type = "kriged")))
  db_idw <- suppressWarnings(suppressMessages(get_sediment("dbSEABED", "surface", surface_type = "inverse-distance")))
  ebs_surf <- suppressWarnings(suppressMessages(get_sediment("EBSSED", "surface", surface_type = "kriged")))
  db_pts <- get_sediment("dbSEABED", "points")
  ebs_pts <- get_sediment("EBSSED", "points")

  expect_s3_class(db_surf, "stars")
  expect_s3_class(db_krige, "stars")
  expect_s3_class(db_idw, "stars")
  expect_s3_class(ebs_surf, "stars")
  expect_equal(names(db_surf), "phi")
  expect_equal(names(db_krige), "phi")
  expect_equal(names(db_idw), "phi")
  expect_equal(names(ebs_surf), "phi")
  expect_equal(length(dim(db_surf)), 2L)
  expect_equal(length(dim(db_idw)), 2L)

  expect_equal(db_surf, db_krige)
  expect_equal(dim(db_surf), dim(db_idw))
  expect_true(sf::st_crs(db_surf) == sf::st_crs(db_idw))
  expect_true(sf::st_crs(db_surf) == sf::st_crs(ebs_surf))
  expect_gt(cor(as.vector(db_surf[[1]]), as.vector(db_idw[[1]]), use = "complete.obs"), 0.8)
  expect_lt(max(db_surf[[1]], na.rm = TRUE), 10)
  expect_gt(max(db_idw[[1]], na.rm = TRUE), 10)

  expect_error(
    get_sediment("EBSSED", "surface", surface_type = "inverse-distance"),
    "inverse-distance"
  )
  expect_error(get_sediment("dbSEABED", "surface", surface_type = "invalid"))

  expect_s3_class(db_pts, "sf")
  expect_s3_class(ebs_pts, "sf")
  expect_gt(nrow(db_pts), nrow(ebs_pts))
  expect_true("phi" %in% names(db_pts))
  expect_true("phi" %in% names(ebs_pts))
})

test_that("rotate_lon converts between -180/180 and 0/360", {
  lons_180 <- c(-180, -170, -1, 0, 1, 170)
  lons_360 <- c(180, 190, 359, 0, 1, 170)

  expect_equal(rotate_lon(lons_180, from = "-180/180"), lons_360)
  expect_equal(rotate_lon(lons_360, from = "0/360"), lons_180)
  expect_equal(rotate_lon(rotate_lon(lons_180, "-180/180"), "0/360"), lons_180)
  expect_equal(rotate_lon(360, from = "0/360"), 0)
  expect_equal(rotate_lon(180, from = "-180/180"), 180)
})
