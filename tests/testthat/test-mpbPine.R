test_that("mpbPine builds the pine map and pineDT on a grid that straddles AB and SK", {
  skip_on_cran()
  skip_if_not_installed("googledrive")
  skip_if_not(googledrive::drive_has_token(), "needs Google Drive access for the AB and SK pine maps")
  suppressPackageStartupMessages(library(SpaDES.core))

  ## a 40 km square on the AB/SK border (110 W), on a tmerc grid unlike the pine data's Lambert
  tm <- "+proj=tmerc +lat_0=0 +lon_0=-115 +k=0.9992 +x_0=500000 +y_0=0 +datum=NAD83 +units=m +no_defs"
  centre <- sf::st_coordinates(sf::st_transform(sf::st_sfc(sf::st_point(c(-110, 54.5)), crs = 4326), tm))
  rtm <- terra::rast(xmin = centre[1] - 20000, xmax = centre[1] + 20000, ymin = centre[2] - 20000,
                     ymax = centre[2] + 20000, resolution = 500, crs = tm, vals = 1)
  sa <- sf::st_as_sf(terra::as.polygons(terra::ext(rtm), crs = tm))

  mySim <- simInit(times = list(start = 0, end = 1),
                   params = list(mpbPine = list(.plotInitialTime = NA)),
                   modules = "mpbPine",
                   objects = list(rasterToMatch = rtm, studyArea = sa),
                   paths = list(modulePath = dirname(normalizePath(test_path("..", ".."))),
                                outputPath = file.path(tempdir(), "outputs")))
  out <- spades(mySim, debug = FALSE)

  expect_true(terra::compareGeom(out$pineMap, rtm, stopOnError = FALSE))
  vals <- terra::values(out$pineMap, mat = FALSE)
  x <- terra::xFromCell(rtm, seq_len(terra::ncell(rtm)))
  expect_gt(sum(!is.na(vals[x < centre[1] - 5000])), 0) # AB, clear of the border
  expect_gt(sum(!is.na(vals[x > centre[1] + 5000])), 0) # SK
  expect_true(all(vals >= 0 & vals <= 100, na.rm = TRUE)) # percent cover
  expect_equal(nrow(out$pineDT), terra::ncell(rtm))
  expect_true(all(out$pineDT$PROPPINE >= 0 & out$pineDT$PROPPINE <= 1))
})

test_that("with lowMemory, the pine map is written in the run's outputPath, not the shared inputPath", {
  skip_on_cran()
  skip_if_not_installed("googledrive")
  skip_if_not(googledrive::drive_has_token(), "needs Google Drive access for the AB and SK pine maps")
  suppressPackageStartupMessages(library(SpaDES.core))
  ## 2026-12-14: every study area wrote inputPath/pineMap_AB_SK.tif, so a cached pineMap pointed at whichever
  ## study area wrote it last (an ecoregions run read Kevan's 100 x 100 grid: "Access window out of range")
  tm <- "+proj=tmerc +lat_0=0 +lon_0=-115 +k=0.9992 +x_0=500000 +y_0=0 +datum=NAD83 +units=m +no_defs"
  centre <- sf::st_coordinates(sf::st_transform(sf::st_sfc(sf::st_point(c(-110, 54.5)), crs = 4326), tm))
  rtm <- terra::rast(xmin = centre[1] - 5000, xmax = centre[1] + 5000, ymin = centre[2] - 5000,
                     ymax = centre[2] + 5000, resolution = 500, crs = tm, vals = 1)
  sa <- sf::st_as_sf(terra::as.polygons(terra::ext(rtm), crs = tm))
  outPath <- file.path(tempdir(), "outputsLowMemory")
  inPath <- file.path(tempdir(), "inputsLowMemory")
  mySim <- simInit(times = list(start = 0, end = 1),
                   params = list(mpbPine = list(.plotInitialTime = NA, lowMemory = TRUE)),
                   modules = "mpbPine",
                   objects = list(rasterToMatch = rtm, studyArea = sa),
                   paths = list(modulePath = dirname(normalizePath(test_path("..", ".."))),
                                inputPath = inPath, outputPath = outPath))
  out <- spades(mySim, debug = FALSE)
  expect_identical(normalizePath(terra::sources(out$pineMap)), normalizePath(file.path(outPath, "pineMap_AB_SK.tif")))
  expect_false(file.exists(file.path(inPath, "pineMap_AB_SK.tif")))
})

test_that("pineSource = 'SCANFI' builds the pine map from SCANFI cover, on the grid, with no inventory gaps", {
  skip_on_cran()
  skip_if_not_installed("googledrive")
  skip_if_not(googledrive::drive_has_token(), "needs Google Drive access for SCANFI")
  suppressPackageStartupMessages(library(SpaDES.core))
  ## the same AB/SK border square as above: the provincial map is NA outside mapped pine stands,
  ## SCANFI has a cover value in every cell of the study area
  tm <- "+proj=tmerc +lat_0=0 +lon_0=-115 +k=0.9992 +x_0=500000 +y_0=0 +datum=NAD83 +units=m +no_defs"
  centre <- sf::st_coordinates(sf::st_transform(sf::st_sfc(sf::st_point(c(-110, 54.5)), crs = 4326), tm))
  rtm <- terra::rast(xmin = centre[1] - 20000, xmax = centre[1] + 20000, ymin = centre[2] - 20000,
                     ymax = centre[2] + 20000, resolution = 500, crs = tm, vals = 1)
  sa <- sf::st_as_sf(terra::as.polygons(terra::ext(rtm), crs = tm))
  run <- function(params) {
    mySim <- simInit(times = list(start = 0, end = 1),
                     params = list(mpbPine = c(list(.plotInitialTime = NA), params)),
                     modules = "mpbPine",
                     objects = list(rasterToMatch = rtm, studyArea = sa),
                     paths = list(modulePath = dirname(normalizePath(test_path("..", ".."))),
                                  outputPath = file.path(tempdir(), "outputsSCANFI")))
    spades(mySim, debug = FALSE)
  }
  out <- run(list(pineSource = "SCANFI", pineDataYear = 2005L))
  expect_true(terra::compareGeom(out$pineMap, rtm, stopOnError = FALSE))
  vals <- terra::values(out$pineMap, mat = FALSE)
  expect_true(all(vals >= 0 & vals <= 100, na.rm = TRUE)) # percent cover
  expect_true(all(vals == 0 | vals >= 10, na.rm = TRUE)) # pineMinCover = 10: less is no pine
  expect_gt(mean(!is.na(vals)), 0.95)
  expect_gt(max(vals, na.rm = TRUE), 0)
  provincial <- terra::values(run(list())$pineMap, mat = FALSE)
  expect_gt(sum(!is.na(vals)), sum(!is.na(provincial)))
  expect_error(run(list(pineSource = "kNN")), "pineSource must be")
  ## pineMinAge: pine in stands younger than 80 (SCANFI age, same year) is no pine; nothing else changes
  old <- terra::values(run(list(pineSource = "SCANFI", pineDataYear = 2005L, pineMinAge = 80))$pineMap, mat = FALSE)
  expect_identical(is.na(old), is.na(vals))
  expect_true(all(old == vals | old == 0, na.rm = TRUE))
  expect_lt(sum(old > 0, na.rm = TRUE), sum(vals > 0, na.rm = TRUE))
  expect_gt(sum(old > 0, na.rm = TRUE), 0)
})
