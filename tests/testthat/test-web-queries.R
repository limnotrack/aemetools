test_that("can get DEM value", {

  skip_if_offline()
  lon <- 176.4376
  lat <- -38.04
  # lon <- 176.2717
  # lat <- -38.079

  elev_lidar <- get_dem_value(lat = lat, lon = lon, use_lidar = TRUE)
  elev_8m_dem <- get_dem_value(lat = lat, lon = lon, use_lidar = FALSE)

  testthat::expect_equal(elev_lidar, 278.655)
  testthat::expect_equal(elev_8m_dem, 278)

})

test_that("can get layer value", {

  skip_if_offline()
  lon <- 175.337788
  lat <- -37.860736

  elev <- get_raster_layer_value(lat = lat, lon = lon, layer_id = 104772)

  testthat::expect_equal(elev, 52.292)

})

test_that("can get DEM raster tile", {
  testthat::skip_if_not_installed("maptiles")
  testthat::skip_if_not_installed("terra")

  skip_if_offline()
  coords <-  nz_dem_metadata[2, ] |>
    sf::st_transform(crs = 4326) |>
    sf::st_centroid() |>
    sf::st_coordinates() |>
    as.numeric()
  lon <- coords[1]
  lat <- coords[2]

  # Make an sf object
  x <- sf::st_point(x = c(lon, lat), dim = "XY") |>
    sf::st_sfc(crs = 4326) |>
    sf::st_as_sf()

  ras <- get_raster_tile(x = x, layer_id = nz_dem_metadata$layer_id[2])

  testthat::expect_true(is(ras, "SpatRaster"))
  # testthat::expect_equal(mean(terra::values(ras), na.rm = TRUE), 14.171946)

})

test_that("can get aerial image raster tile", {
  testthat::skip_if_not_installed("maptiles")
  testthat::skip_if_not_installed("terra")

  skip_if_offline()
  coords <- nz_aerial_imagery_metadata[2, ] |>
    sf::st_transform(crs = 4326) |>
    sf::st_centroid() |>
    sf::st_coordinates() |>
    as.numeric()
  lon <- coords[1]
  lat <- coords[2]

  # Make an sf object
  x <- sf::st_point(x = c(lon, lat), dim = "XY") |>
    sf::st_sfc(crs = 4326) |>
    sf::st_as_sf()

  ras <- get_raster_tile(x = x,
                         layer_id = nz_aerial_imagery_metadata$layer_id[2],
                         zoom = 16)

  testthat::expect_true(is(ras, "SpatRaster"))
  # Tolerance is relative: LINZ can re-process the imagery, which shifts the mean
  testthat::expect_equal(mean(terra::values(ras), na.rm = TRUE), 122.2362,
                         tolerance = 0.01)

})

test_that("can get LINZ basemap raster tile", {
  testthat::skip_if_not_installed("maptiles")
  testthat::skip_if_not_installed("terra")

  skip_if_offline()
  lon <- 176.4376
  lat <- -38.04
  
  # Make an sf object
  x <- sf::st_point(x = c(lon, lat), dim = "XY") |>
    sf::st_sfc(crs = 4326) |>
    sf::st_as_sf()
  ras <- get_linz_basemap_tile(x = x, zoom = 10)

  testthat::expect_true(is(ras, "SpatRaster"))
  rast_mean <- round(mean(terra::values(ras), na.rm = TRUE))
  testthat::expect_equal(rast_mean, 48L)

})

test_that("can get LINZ sf object", {
  testthat::skip_if_not_installed("xml2")

  skip_if_offline()
  key <- Sys.getenv("STATS_NZ_KEY")
  reg_council <- read_web_sf(url = "https://datafinder.stats.govt.nz/",
                             key = key,
                             layer_id = 111182)

  testthat::expect_true(is(reg_council, "sf"))
  testthat::expect_equal(reg_council$REGC2023_V1_00_NAME[1], "Northland Region")

})

test_that("can get LINZ lakes sf object", {
  testthat::skip_if_not_installed("maptiles")
  testthat::skip_if_not_installed("terra")
  testthat::skip_if_not_installed("xml2")

  skip_if_offline()
  lakes <- read_web_sf(url = "https://data.linz.govt.nz",
                       layer_id = 50293)

  lake <- lakes |>
    dplyr::filter(grepl("Pupuke", name)) |>
    dplyr::slice(1)

  dem <- get_dem_raster(x = lake)

  testthat::expect_true(is(dem, "SpatRaster"))

  qu_elev <- query_elev(lake, dem)

  testthat::expect_equal(round(qu_elev, 1), 5.5)
})

test_that("can get layer ids for a lake sf object", {
  testthat::skip_if_not_installed("xml2")

  skip_if_offline()
  lakes <- read_web_sf(url = "https://data.linz.govt.nz",
                       layer_id = 50293)

  lake <- lakes |>
    dplyr::filter(grepl("Pupuke", name)) |>
    dplyr::slice(1)

  layer_ids <- get_layer_ids(x = lake)

  testthat::expect_true(nrow(layer_ids) == 4)
})

test_that("can get LINZ lakes sf object", {
  testthat::skip_if_not_installed("maptiles")
  testthat::skip_if_not_installed("terra")
  testthat::skip_if_not_installed("xml2")

  skip_if_offline()
  lakes <- read_web_sf(url = "https://data.linz.govt.nz",
                       layer_id = 50293)

  lake <- lakes |>
    dplyr::filter(grepl("Pupuke", name)) |>
    dplyr::slice(1)

  dem <- get_dem_raster(x = lake)

  testthat::expect_true(is(dem, "SpatRaster"))

  qu_elev <- query_elev(lake, dem)

  testthat::expect_equal(round(qu_elev, 1), 5.5)
})

test_that("can get tables from MfE", {

  skip_if_offline()
  lake_wq_status <- read_web_table(url = "https://data.mfe.govt.nz/",
                                   layer_id = 109652,
                                   key = Sys.getenv("MFE_KEY"))

  testthat::expect_true(is.data.frame(lake_wq_status))
  testthat::expect_equal(nrow(lake_wq_status), 53382)
})
