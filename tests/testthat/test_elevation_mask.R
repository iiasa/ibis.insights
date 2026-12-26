# Tests for elevation suitability masks

test_that("create_elevation_mask is an S4 generic with class methods", {

  skip_if_not_installed("terra")
  skip_if_not_installed("stars")
  suppressWarnings(requireNamespace("terra", quietly = TRUE))
  suppressWarnings(requireNamespace("stars", quietly = TRUE))

  expect_true(methods::isGeneric("create_elevation_mask"))
  expect_true(methods::hasMethod("create_elevation_mask", "SpatRaster"))
  expect_true(methods::hasMethod("create_elevation_mask", "stars"))
})

test_that("create_elevation_mask creates a binary SpatRaster mask", {

  skip_if_not_installed("terra")
  suppressWarnings(requireNamespace("terra", quietly = TRUE))

  dem <- terra::rast(
    nrow = 1,
    ncol = 7,
    vals = c(100, 150, 200, 250, 300, 350, NA)
  )
  names(dem) <- "dem"

  out <- create_elevation_mask(dem, elevation_range = c(200, 300))

  expect_s4_class(out, "SpatRaster")
  expect_equal(names(out), "dem")
  expect_equal(
    terra::values(out, mat = FALSE),
    c(0, 0, 1, 1, 1, 0, NA)
  )
})

test_that("create_elevation_mask supports linear SpatRaster cutoffs", {

  skip_if_not_installed("terra")
  suppressWarnings(requireNamespace("terra", quietly = TRUE))

  dem <- terra::rast(
    nrow = 1,
    ncol = 7,
    vals = c(100, 150, 200, 250, 300, 350, NA)
  )

  out <- create_elevation_mask(
    dem,
    elevation_range = c(200, 300),
    cutoff = "linear",
    tolerance = 100
  )

  expect_equal(
    terra::values(out, mat = FALSE),
    c(0, 0.5, 1, 1, 1, 0.5, NA)
  )
})

test_that("create_elevation_mask preserves multi-layer SpatRaster soft masks", {

  skip_if_not_installed("terra")
  suppressWarnings(requireNamespace("terra", quietly = TRUE))

  dem <- terra::rast(
    nrow = 1,
    ncol = 3,
    nlyr = 2,
    vals = c(150, 250, 350, 100, 200, 300)
  )
  names(dem) <- c("dem_1", "dem_2")

  out <- create_elevation_mask(
    dem,
    elevation_range = c(200, 300),
    cutoff = "linear",
    tolerance = 100
  )

  expect_s4_class(out, "SpatRaster")
  expect_equal(names(out), names(dem))
  expect_equal(
    unname(terra::values(out, mat = TRUE)),
    matrix(c(0.5, 1, 0.5, 0, 1, 1), ncol = 2)
  )
})

test_that("create_elevation_mask supports negative exponential SpatRaster cutoffs", {

  skip_if_not_installed("terra")
  suppressWarnings(requireNamespace("terra", quietly = TRUE))

  dem <- terra::rast(
    nrow = 1,
    ncol = 6,
    vals = c(100, 150, 200, 250, 300, 350)
  )

  out <- create_elevation_mask(
    dem,
    elevation_range = c(200, 300),
    cutoff = "negative_exponential",
    tolerance = 100
  )

  expect_equal(
    terra::values(out, mat = FALSE),
    exp(c(-1, -0.5, 0, 0, 0, -0.5))
  )
})

test_that("create_elevation_mask supports stars inputs", {

  skip_if_not_installed("stars")
  suppressWarnings(requireNamespace("stars", quietly = TRUE))

  vals <- array(c(150, 200, 250, 350, NA), dim = c(x = 5, y = 1))
  dem <- stars::st_as_stars(list(elevation = vals))

  out <- create_elevation_mask(
    dem,
    elevation_range = c(200, 300),
    cutoff = "linear",
    tolerance = 100
  )

  expect_s3_class(out, "stars")
  expect_equal(names(out), "elevation")
  expect_equal(stars::st_dimensions(out), stars::st_dimensions(dem))
  expect_equal(
    as.numeric(out[["elevation"]]),
    c(0.5, 1, 1, 0.5, NA)
  )
})

test_that("create_elevation_mask validates inputs", {

  skip_if_not_installed("terra")
  suppressWarnings(requireNamespace("terra", quietly = TRUE))

  dem <- terra::rast(nrow = 1, ncol = 2, vals = c(200, 300))

  expect_error(create_elevation_mask(dem, elevation_range = 200))
  expect_error(create_elevation_mask(dem, elevation_range = c(300, 200)))
  expect_error(
    create_elevation_mask(
      dem,
      elevation_range = c(200, 300),
      cutoff = "linear"
    ),
    "tolerance"
  )
  expect_error(
    create_elevation_mask(
      dem,
      elevation_range = c(200, 300),
      cutoff = "negative_exponential",
      tolerance = 0
    ),
    "tolerance"
  )
  expect_error(create_elevation_mask(data.frame(x = 1), c(200, 300)), "dem must")
})

test_that("apply_elevation_mask repeats static SpatRaster masks over temporal projections", {

  skip_if_not_installed("terra")
  suppressWarnings(requireNamespace("terra", quietly = TRUE))

  mask <- terra::rast(nrow = 1, ncol = 2, vals = c(0.5, 1))
  species_1 <- terra::rast(nrow = 1, ncol = 2, vals = c(2, 4))
  species_2 <- terra::rast(nrow = 1, ncol = 2, vals = c(10, 20))
  species <- c(species_1, species_2)
  names(species) <- c("species_2000", "species_2020")
  terra::time(species, tstep = "years") <- c(2000, 2020)

  out <- apply_elevation_mask(mask, species)

  expect_s4_class(out, "SpatRaster")
  expect_equal(names(out), names(species))
  expect_equal(terra::nlyr(out), 2)
  expect_equal(
    unname(terra::values(out, mat = TRUE)),
    matrix(c(1, 4, 5, 20), ncol = 2)
  )
  expect_equal(as.integer(as.numeric(terra::time(out))), c(2000, 2020))
})

test_that("apply_elevation_mask aligns temporal SpatRaster masks to species time", {

  skip_if_not_installed("terra")
  suppressWarnings(requireNamespace("terra", quietly = TRUE))

  mask_2000 <- terra::rast(nrow = 1, ncol = 1, vals = 0.5)
  mask_2020 <- terra::rast(nrow = 1, ncol = 1, vals = 0.25)
  mask <- c(mask_2000, mask_2020)
  terra::time(mask, tstep = "years") <- c(2000, 2020)

  species <- terra::rast(nrow = 1, ncol = 1, nlyr = 3, vals = 2)
  terra::time(species, tstep = "years") <- c(1990, 2010, 2030)

  out <- apply_elevation_mask(mask, species)

  expect_s4_class(out, "SpatRaster")
  expect_equal(as.numeric(terra::values(out, mat = TRUE)[1, ]), c(1, 1, 0.5))
  expect_equal(as.integer(as.numeric(terra::time(out))), c(1990, 2010, 2030))
})

test_that("apply_elevation_mask resamples masks to the species grid", {

  skip_if_not_installed("terra")
  suppressWarnings(requireNamespace("terra", quietly = TRUE))

  mask <- terra::rast(
    nrow = 1, ncol = 1,
    xmin = 0, xmax = 2, ymin = 0, ymax = 2,
    vals = 0.5
  )
  species <- terra::rast(
    nrow = 2, ncol = 2,
    xmin = 0, xmax = 2, ymin = 0, ymax = 2,
    vals = 2
  )

  out <- apply_elevation_mask(mask, species)

  expect_equal(terra::values(out, mat = FALSE), rep(1, 4))
})

test_that("apply_elevation_mask supports stars masks", {

  skip_if_not_installed("terra")
  skip_if_not_installed("stars")
  suppressWarnings(requireNamespace("terra", quietly = TRUE))
  suppressWarnings(requireNamespace("stars", quietly = TRUE))

  mask <- terra::rast(nrow = 1, ncol = 2, vals = c(0.5, 1))
  mask_stars <- stars::st_as_stars(mask)
  species <- terra::rast(nrow = 1, ncol = 2, vals = c(2, 4))
  species_stars <- stars::st_as_stars(species)

  out_raster <- apply_elevation_mask(mask_stars, species)
  out_stars <- apply_elevation_mask(mask_stars, species_stars)

  expect_s4_class(out_raster, "SpatRaster")
  expect_equal(terra::values(out_raster, mat = FALSE), c(1, 4))
  expect_s3_class(out_stars, "stars")
  expect_equal(as.numeric(out_stars[[1]]), c(1, 4))
})

test_that("apply_elevation_mask applies static SpatRaster masks to temporal stars projections", {

  skip_if_not_installed("terra")
  skip_if_not_installed("stars")
  suppressWarnings(requireNamespace("terra", quietly = TRUE))
  suppressWarnings(requireNamespace("stars", quietly = TRUE))

  mask <- terra::rast(nrow = 1, ncol = 2, vals = c(0.5, 1))
  species_1 <- terra::rast(nrow = 1, ncol = 2, vals = c(2, 4))
  species_2 <- terra::rast(nrow = 1, ncol = 2, vals = c(10, 20))
  species <- c(species_1, species_2)
  terra::time(species) <- as.Date(c("2000-01-01", "2020-01-01"))

  species_stars <- stars::st_as_stars(species)
  species_dims <- stars::st_dimensions(species_stars)
  names(species_dims)[3] <- "Time"
  stars::st_dimensions(species_stars) <- species_dims

  out <- apply_elevation_mask(mask, species_stars)

  expect_s3_class(out, "stars")
  expect_equal(names(stars::st_dimensions(out))[3], "time")
  expect_equal(as.numeric(out[[1]]), c(1, 4, 5, 20))
  expect_equal(
    as.character(stars::st_get_dimension_values(out, "time")),
    c("2000-01-01", "2020-01-01")
  )
})

test_that("apply_elevation_mask validates mask inputs", {

  skip_if_not_installed("terra")
  suppressWarnings(requireNamespace("terra", quietly = TRUE))

  dem <- terra::rast(nrow = 1, ncol = 2, vals = c(200, 300))
  species <- terra::rast(nrow = 1, ncol = 2, vals = 1)

  expect_error(apply_elevation_mask(dem, species), "\\[0, 1\\]")
  expect_error(apply_elevation_mask(data.frame(x = 1), species), "SpatRaster or stars")
})

test_that("create_elevation_bands stores band shares that sum to 1", {

  skip_if_not_installed("terra")
  suppressWarnings(requireNamespace("terra", quietly = TRUE))

  # Two coarse cells of 2 x 2 fine cells; the last coarse cell has no data.
  dem <- terra::rast(
    nrow = 2, ncol = 6, xmin = 0, xmax = 6, ymin = 0, ymax = 2,
    vals = c(-50, 0, 100, 200, NA, NA,
             50, NA, 300, 300, NA, NA)
  )
  coarse <- terra::rast(nrow = 1, ncol = 3, xmin = 0, xmax = 6, ymin = 0, ymax = 2)

  bands <- create_elevation_bands(dem, coarse, breaks = c(-100, 0, 100, 200, 300))

  expect_s4_class(bands, "SpatRaster")
  expect_equal(
    names(bands),
    c("elevation_-100_0", "elevation_0_100", "elevation_100_200", "elevation_200_300")
  )
  expect_true("elevation_bands" %in% unlist(terra::metags(bands)))
  # Shares of the cells with data; the upper edge (300) is in the last band.
  expect_equal(
    unname(terra::values(bands)),
    rbind(c(1/3, 2/3, 0, 0), c(0, 0, 0.25, 0.75), rep(NA_real_, 4)),
    tolerance = 1e-6
  )

  # A zone outside all bands gives 0, and missing data stay missing.
  outside <- create_elevation_mask(bands, c(1000, 2000))
  expect_equal(terra::values(outside, mat = FALSE), c(0, 0, NA))

  # stars inputs give the same bands
  bands_stars <- create_elevation_bands(
    stars::st_as_stars(dem), stars::st_as_stars(terra::init(coarse, 1)),
    breaks = c(-100, 0, 100, 200, 300)
  )
  expect_equal(terra::values(bands_stars), terra::values(bands))
})

test_that("masks from elevation bands match the averaged fine mask", {

  skip_if_not_installed("terra")
  suppressWarnings(requireNamespace("terra", quietly = TRUE))

  dem <- terra::rast(system.file("ex/elev.tif", package = "terra"))
  coarse <- terra::aggregate(terra::rast(dem), 25)
  one <- terra::init(coarse, 1)
  exact <- function(...) {
    suppressMessages(apply_elevation_mask(create_elevation_mask(dem, ...), one))
  }
  max_error <- function(bands, ...) {
    diff <- abs(create_elevation_mask(bands, ...) - exact(...))
    terra::global(diff, "max", na.rm = TRUE)[1, 1]
  }

  bands <- create_elevation_bands(dem, coarse)
  expect_equal(names(bands)[c(1, terra::nlyr(bands))],
               c("elevation_-100_-75", "elevation_8800_8900"))
  expect_equal(range(terra::values(sum(bands)), na.rm = TRUE), c(1, 1), tolerance = 1e-6)

  # Limits on band edges, limits inside a band, and soft cutoffs
  expect_lt(max_error(bands, c(250, 1200)), 1e-6)
  expect_lt(max_error(bands, c(330, 470)), 0.05)
  expect_lt(max_error(bands, c(250, 300), "linear", 100), 0.02)
  expect_lt(max_error(bands, c(250, 300), "negative_exponential", 100), 0.02)

  # Store once, then load and use per species
  file <- tempfile(fileext = ".tif")
  on.exit(unlink(file))
  create_elevation_bands(dem, coarse, outfile = file)
  stored <- terra::rast(file)
  expect_equal(names(stored), names(bands))
  expect_true("elevation_bands" %in% unlist(terra::metags(stored)))
  mask <- create_elevation_mask(stored, c(330, 470))
  expect_equal(names(mask), "elevation_mask")
  expect_equal(
    terra::values(mask),
    terra::values(create_elevation_mask(bands, c(330, 470))),
    tolerance = 1e-6
  )

  # Selected layers lose the tag but are still read as bands
  picked <- stored[[which(names(stored) == "elevation_250_275")]]
  expect_equal(
    terra::values(create_elevation_mask(picked, c(250, 275)), mat = FALSE),
    terra::values(picked, mat = FALSE)
  )

  # The full range is a valid `other` layer (never above 1) and leaves lu as is
  full <- create_elevation_mask(stored, c(-100, 8900))
  out <- insights_fraction(range = one, lu = one * 0.4, other = full)
  expect_equal(range(terra::values(out), na.rm = TRUE), c(0.4, 0.4), tolerance = 1e-6)
  out <- insights_fraction(range = one, lu = one * 0.4, other = mask)
  expect_equal(terra::values(out, mat = FALSE), 0.4 * terra::values(mask, mat = FALSE))

  expect_error(create_elevation_mask(stars::read_stars(file), c(330, 470)), "terra::rast")
  expect_error(create_elevation_mask(stars::st_as_stars(bands), c(330, 470)), "terra::rast")
})

test_that("elevation bands validate inputs", {

  skip_if_not_installed("terra")
  suppressWarnings(requireNamespace("terra", quietly = TRUE))

  dem <- terra::rast(nrow = 2, ncol = 2, vals = c(-430, 50, 150, 200))
  coarse <- terra::rast(nrow = 1, ncol = 1)

  # Values outside breaks are kept in the outermost band
  expect_warning(
    bands <- create_elevation_bands(dem, coarse, breaks = c(-100, 0, 100, 200)),
    "-430"
  )
  expect_equal(as.numeric(terra::values(bands)), c(0.25, 0.25, 0.5))

  expect_error(create_elevation_bands(dem, coarse, breaks = c(0, 100, 50)), "breaks")
  expect_error(create_elevation_bands(dem, coarse, breaks = 100), "breaks")
  expect_error(create_elevation_bands(c(dem, dem), coarse), "single layer")
  expect_error(create_elevation_bands(terra::init(dem, NA), coarse), "no elevation values")

  expect_error(create_elevation_mask(bands, c(50, 50)), "no width")
  expect_error(create_elevation_mask(bands, c(100, 0)), "elevation_range")
  renamed <- bands
  names(renamed) <- c("a", "b", "c")
  expect_error(create_elevation_mask(renamed, c(0, 100)), "layer names")
})
