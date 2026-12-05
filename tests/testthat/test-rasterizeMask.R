test_that("rasterizeMask reprojects polygons to the raster's CRS", {
  skip_if_not_installed("fasterize")
  suppressPackageStartupMessages(library(reproducible)) # maskInputs, as in the module
  exprs <- parse(test_path("..", "..", "mpbPine.R"))
  isFn <- vapply(exprs, function(e) is.call(e) && identical(e[[2]], as.name("rasterizeMask")), logical(1))
  eval(exprs[[which(isFn)]])

  ## a square in Canada Lambert, written to a gpkg like the AB pine layer
  lam <- "ESRI:102002"
  tm <- "+proj=tmerc +lat_0=0 +lon_0=-115 +k=0.9992 +x_0=500000 +y_0=0 +datum=NAD83 +units=m +no_defs"
  centre <- sf::st_transform(sf::st_sfc(sf::st_point(c(-117.5, 54.3)), crs = 4326), lam)
  poly <- sf::st_sf(PCT_P = 5, geometry = sf::st_buffer(centre, 20000, endCapStyle = "SQUARE"))
  gpkg <- tempfile(fileext = ".gpkg")
  sf::st_write(poly, gpkg, layer = "OVERSTOREY_PINE", quiet = TRUE)

  ## a raster on a different CRS (Kevan's grid) covering the square
  ctm <- sf::st_coordinates(sf::st_transform(centre, tm))
  rtm <- terra::rast(xmin = ctm[1] - 25000, xmax = ctm[1] + 25000, ymin = ctm[2] - 25000,
                     ymax = ctm[2] + 25000, resolution = 500, crs = tm, vals = 1)

  out <- rasterizeMask(gpkg, rasterToMatch = rtm, layer = "OVERSTOREY_PINE")
  expect_gt(terra::global(out, "notNA")[[1]], 0)
  expect_equal(terra::global(out, "max", na.rm = TRUE)[[1]], 5)
})
