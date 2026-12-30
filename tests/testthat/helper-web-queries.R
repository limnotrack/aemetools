# Skip when a live web service can't be queried from this machine
skip_if_no_web_service <- function(host, key_name) {
  testthat::skip_if_offline(host)
  testthat::skip_if(Sys.getenv(key_name) == "",
                    paste(key_name, "is not set"))
}

# Check that `ras` is a usable map tile covering the point `x`.
#
# Tiles are rendered images from live services, so exact pixel values change
# when a provider re-processes the data or changes the image format (e.g. adds
# an alpha band). Check the properties we rely on instead.
expect_valid_tile <- function(ras, x) {
  testthat::expect_s4_class(ras, "SpatRaster")
  if (!inherits(ras, "SpatRaster")) return(invisible(ras))

  # Colour bands only: a fourth band is transparency
  colour <- terra::subset(ras, seq_len(min(3, terra::nlyr(ras))))
  vals <- terra::values(colour)
  vals <- vals[!is.na(vals)]

  testthat::expect_gt(length(vals), 0)
  testthat::expect_true(all(vals >= 0 & vals <= 255))
  # A blank or placeholder tile has a single value
  testthat::expect_gt(length(unique(vals)), 1)

  # The tile is for the requested location
  xy <- sf::st_coordinates(sf::st_transform(x, terra::crs(ras)))
  testthat::expect_false(is.na(terra::cellFromXY(ras, xy[, 1:2, drop = FALSE])))

  invisible(ras)
}
