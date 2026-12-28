# 3D ordinary kriging of dbSEABED sediment grain size (phi) across the full IDW
# domain using log10(depth) as the vertical coordinate.
#
# Aggregates point observations to the 1 km dbSEABED raster grid, estimates 3D
# anisotropic Matern (smoothness = 1.0) covariance parameters using GpGp on a
# 10 km declustered set (avoiding nearshore clustering bias), and runs local
# ordinary kriging in gstat using a measurement-error ("Err") nugget so
# observed 1 km cell centers are smoothed rather than spiked.

# Setup -----------------------------------------------------------------------

library("dplyr")
library("sf")
library("sp")
library("terra")
library("gstat")
library("GpGp")
library("here")
library("foreach")
library("doParallel")

set.seed(2026)

n_cores <- min(10L, max(1L, parallel::detectCores() - 2L))
decluster_m <- 10000
nmax <- 100

# Load and preprocess points and bathymetry -----------------------------------

db_pts <- sf::read_sf(here("inst", "GIS", "dbSEABED_phi_pts"))
db_raster <- terra::rast(here("inst", "GIS", "dbSEABED_phi.nc"))
crs_wkt <- sf::st_crs(db_pts)$wkt
terra::crs(db_raster) <- crs_wkt

# Project 30-arcsecond ETOPO mosaic onto the exact 1 km dbSEABED grid so both
# training points and target cells share cell-aligned depths without a seam
bathy_raster <- terra::rast(here("data-raw", "etopo_bedrock_30arcsecond.tif")) |>
  terra::project(db_raster, method = "bilinear")
bathy_vals <- terra::values(bathy_raster)[, 1]
ocean_vals <- terra::values(db_raster)[, 1]

stopifnot(
  "Projected bathymetry has missing values over dbSEABED ocean cells" =
    sum(!is.na(ocean_vals) & is.na(bathy_vals)) == 0
)

coords <- sf::st_coordinates(db_pts)
cell_id <- terra::cellFromXY(db_raster, coords)
cell_xy <- terra::xyFromCell(db_raster, cell_id)

# Aggregate to 1 km target cell means to match output support and remove
# exact/sub-km duplicate locations; floor depth at 1 m before log10 transform
pts_1km <- data.frame(
  cell = cell_id,
  x = cell_xy[, 1],
  y = cell_xy[, 2],
  phi = db_pts$phi
) |>
  filter(!is.na(cell)) |>
  group_by(cell, x, y) |>
  summarize(phi = mean(phi), .groups = "drop") |>
  mutate(
    x_km = x / 1000,
    y_km = y / 1000,
    depth_m = pmax(-bathy_vals[cell], 1),
    log_depth = log10(depth_m)
  )

stopifnot(
  "No 1 km aggregated dbSEABED points fall inside dbSEABED_phi.nc extent" = nrow(pts_1km) > 0,
  "Missing bathymetry values at aggregated dbSEABED points" = !anyNA(pts_1km$log_depth)
)

# Estimate 3D anisotropic Matern parameters via GpGp --------------------------

# Thin to 1 cell per 10 km square so range parameters are not biased towards
# covariance typical of nearshore, more highly variable observations
d_declust <- pts_1km |>
  mutate(bx = floor(x / decluster_m), by = floor(y / decluster_m)) |>
  group_by(bx, by) |>
  slice_sample(n = 1) |>
  ungroup()

# Fit Vecchia Gaussian process with separate length-scales for lat / long / log-depth
gp_fit <- GpGp::fit_model(
  y = d_declust$phi,
  locs = as.matrix(d_declust[, c("x_km", "y_km", "log_depth")]),
  X = matrix(1, nrow = nrow(d_declust), ncol = 1),
  covfun_name = "matern_scaledim",
  start_parms = c(var(d_declust$phi) * 0.6, 150, 150, 0.5, 1.0, 0.6),
  fixed_parms = 5,
  m_seq = c(10, 30),
  silent = TRUE
)

stopifnot(
  "GpGp model fit did not converge" = isTRUE(gp_fit$conv)
)

# Extract Matern covariance parameters from GpGp fit
psill <- gp_fit$covparms[1]
range_x_km <- gp_fit$covparms[2]
range_y_km <- gp_fit$covparms[3]
range_logd <- gp_fit$covparms[4]
nugget <- psill * gp_fit$covparms[6]

stopifnot(
  "Invalid GpGp variance or length-scale estimates" = all(
    is.finite(c(psill, range_x_km, range_y_km, range_logd, nugget)) &
      c(psill, range_x_km, range_y_km, range_logd, nugget) > 0
  )
)

# Will scale coordinates by estimated range before kriging, 
# so fix range to 1 here
vgm_fit <- gstat::vgm(
  psill = psill,
  model = "Mat",
  range = 1.0,
  nugget = nugget,
  kappa = 1.0
)

# Treat nugget as measurement error ("Err") rather than micro-scale variation ("Nug") 
# so predictions at observed 1 km cell centers are smoothed estimates
vgm_fit$model[1] <- "Err"

# Run parallel 3D ordinary kriging --------------------------------------------

valid_cells <- which(!is.na(ocean_vals))
grid_xy <- terra::xyFromCell(db_raster, valid_cells)

# Scale coordinates by their fitted GpGp length-scales
grid_xyz <- cbind(
  x = (grid_xy[, 1] / 1000) / range_x_km,
  y = (grid_xy[, 2] / 1000) / range_y_km,
  z = log10(pmax(-bathy_vals[valid_cells], 1)) / range_logd
)

train_sp <- sp::SpatialPointsDataFrame(
  coords = cbind(
    x = pts_1km$x_km / range_x_km,
    y = pts_1km$y_km / range_y_km,
    z = pts_1km$log_depth / range_logd
  ),
  data = data.frame(phi = pts_1km$phi)
)

# Split into smaller changes to parallelize over
chunks <- split(
  seq_len(nrow(grid_xyz)),
  cut(seq_len(nrow(grid_xyz)), breaks = n_cores * 5L, labels = FALSE)
)

doParallel::registerDoParallel(cores = n_cores)

pred_phi <- foreach(
  ch = chunks,
  .combine = c,
  .packages = c("sp", "gstat")
) %dopar% {
  pts <- sp::SpatialPoints(coords = grid_xyz[ch, , drop = FALSE])
  krige_out <- gstat::krige(
    phi ~ 1,
    locations = train_sp,
    newdata = pts,
    model = vgm_fit,
    nmax = nmax,
    debug.level = 0
  )
  krige_out$var1.pred
}

doParallel::stopImplicitCluster()

stopifnot(
  "Prediction length does not match valid raster cells" = length(pred_phi) == length(valid_cells),
  "Kriging predictions contain NA values" = !anyNA(pred_phi)
)

# Write kriged raster ---------------------------------------------------------

krige_raster <- terra::rast(db_raster)
raster_vals <- rep(NA_real_, terra::ncell(krige_raster))
raster_vals[valid_cells] <- pred_phi
terra::values(krige_raster) <- raster_vals
names(krige_raster) <- "phi"
terra::crs(krige_raster) <- crs_wkt

# Write GeoTIFF
terra::writeRaster(
  krige_raster,
  filename = here("inst", "GIS", "dbSEABED_phi_krige.tif"),
  overwrite = TRUE,
  datatype = "FLT4S",
  gdal = c("COMPRESS=DEFLATE", "PREDICTOR=3")
)
