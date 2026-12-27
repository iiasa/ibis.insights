#' Create an elevation suitability mask
#'
#' @description
#' Convert a digital elevation model (DEM) to a suitability mask from a
#' species-specific preferred elevation interval. Values inside the preferred
#' interval receive a value of 1. Values outside the interval can either be set
#' to 0 directly or down-weighted with a linear or negative exponential cutoff.
#'
#' @param dem A [`terra::SpatRaster`] or [`stars`] object containing elevation
#'   values, or the [`terra::SpatRaster`] of elevation bands made by
#'   \code{\link{create_elevation_bands}()}.
#' @param elevation_range A two-element [`numeric`] vector giving the minimum
#'   and maximum suitable elevation, in the same units as \code{dem}.
#' @param cutoff A [`character`] cutoff type. One of \code{"binary"},
#'   \code{"linear"}, \code{"negative_exponential"}, or \code{"exponential"}.
#'   \code{"exponential"} is accepted as an alias for
#'   \code{"negative_exponential"}.
#' @param tolerance A single positive [`numeric`] value, in the same units as
#'   \code{dem}, describing the uncertainty distance outside
#'   \code{elevation_range}. Required for \code{"linear"} and
#'   \code{"negative_exponential"} cutoffs. It is ignored for
#'   \code{"binary"}.
#'
#' @returns An object of the same class, dimensions, and attribute names as
#'   \code{dem}, with values in \code{[0, 1]}. Missing elevation values are
#'   preserved. For elevation bands, a single layer \code{elevation_mask} with
#'   the share of each cell that is suitable.
#'
#' @details
#' For soft cutoffs, the threshold distance \eqn{d} is the elevation distance
#' to the closest threshold: \eqn{d = 0} inside \code{elevation_range},
#' \eqn{min - x} below the lower threshold, and \eqn{x - max} above the upper
#' threshold. The binary cutoff uses direct threshold comparisons and does not
#' construct an intermediate distance raster. Soft cutoffs evaluate lower and
#' upper threshold distances only for cells outside the preferred interval.
#'
#' The supported cutoffs are:
#' \itemize{
#'   \item \code{"binary"}: \eqn{1} inside the preferred range and \eqn{0}
#'         outside it.
#'   \item \code{"linear"}: \eqn{max(0, 1 - d / tolerance)}.
#'   \item \code{"negative_exponential"}: \eqn{exp(-d / tolerance)}.
#' }
#'
#' \strong{Coarser species grids.} Always mask the fine DEM, never a DEM that
#' was averaged to a coarser grid: the average hides most of the elevations
#' within a cell. \code{\link{apply_elevation_mask}()} and the \code{other}
#' argument of \code{\link{insights_fraction}()} average a fine mask to the
#' species grid, which gives the share of each coarse cell that is suitable.
#' This share should not be thresholded again. To mask many species, prepare the
#' DEM once with \code{\link{create_elevation_bands}()} and pass the bands as
#' \code{dem}. Only the bands that overlap the suitable elevations are read, and
#' their shares are summed.
#'
#' @examples
#' require(terra)
#'
#' dem <- terra::rast(
#'   nrow = 1,
#'   ncol = 6,
#'   vals = c(100, 150, 200, 250, 300, 350)
#' )
#'
#' create_elevation_mask(dem, elevation_range = c(200, 300))
#' create_elevation_mask(
#'   dem,
#'   elevation_range = c(200, 300),
#'   cutoff = "linear",
#'   tolerance = 100
#' )
#' create_elevation_mask(
#'   dem,
#'   elevation_range = c(200, 300),
#'   cutoff = "negative_exponential",
#'   tolerance = 100
#' )
#'
#' require(stars)
#' create_elevation_mask(stars::st_as_stars(dem), c(200, 300))
#'
#' @author Martin Jung
#' @keywords utils
#' @name create_elevation_mask
#' @export
NULL

#' @name create_elevation_mask
#' @rdname create_elevation_mask
#' @exportMethod create_elevation_mask
#' @export
methods::setGeneric(
  "create_elevation_mask",
  signature = methods::signature("dem"),
  function(
    dem,
    elevation_range,
    cutoff = c("binary", "linear", "negative_exponential", "exponential"),
    tolerance = NULL
  ) standardGeneric("create_elevation_mask")
)

#' @name create_elevation_mask
#' @rdname create_elevation_mask
#' @aliases create_elevation_mask,SpatRaster-method
#' @usage \S4method{create_elevation_mask}{SpatRaster}(dem,elevation_range,cutoff,tolerance)
methods::setMethod(
  "create_elevation_mask",
  methods::signature(dem = "SpatRaster"),
  function(
    dem,
    elevation_range,
    cutoff = c("binary", "linear", "negative_exponential", "exponential"),
    tolerance = NULL
  ) {
    if(is_elevation_bands(dem)) {
      return(mask_from_bands(dem, elevation_range, cutoff, tolerance))
    }

    assertthat::assert_that(
      is.numeric(elevation_range),
      length(elevation_range) == 2,
      all(is.finite(elevation_range)),
      elevation_range[1] <= elevation_range[2],
      msg = "elevation_range must be a finite numeric vector c(min, max)."
    )

    cutoff <- match.arg(
      cutoff,
      choices = c("binary", "linear", "negative_exponential", "exponential"),
      several.ok = FALSE
    )
    if(cutoff == "exponential") {
      cutoff <- "negative_exponential"
    }

    if(cutoff == "binary") {
      if(!is.null(tolerance)) {
        assertthat::assert_that(
          is.numeric(tolerance),
          length(tolerance) == 1,
          !is.na(tolerance),
          tolerance >= 0,
          msg = "tolerance must be a single non-negative numeric value."
        )
      }
    } else {
      assertthat::assert_that(
        !is.null(tolerance),
        is.numeric(tolerance),
        length(tolerance) == 1,
        is.finite(tolerance),
        tolerance > 0,
        msg = "tolerance must be a single positive numeric value for soft cutoffs."
      )
    }

    elev_min <- elevation_range[1]
    elev_max <- elevation_range[2]

    if(cutoff == "binary") {
      out <- (dem >= elev_min & dem <= elev_max) * 1
    } else {
      out <- terra::app(dem, fun = function(x) {
        out <- x
        storage.mode(out) <- "double"
        out[] <- 1
        out[is.na(x)] <- NA_real_

        below <- !is.na(x) & x < elev_min
        above <- !is.na(x) & x > elev_max

        if(cutoff == "linear") {
          out[below] <- pmax(0, 1 - (elev_min - x[below]) / tolerance)
          out[above] <- pmax(0, 1 - (x[above] - elev_max) / tolerance)
        } else {
          out[below] <- exp(-(elev_min - x[below]) / tolerance)
          out[above] <- exp(-(x[above] - elev_max) / tolerance)
        }

        out
      })
    }
    names(out) <- names(dem)

    assertthat::assert_that(
      inherits(out, "SpatRaster")
    )
    out
  }
)

#' @name create_elevation_mask
#' @rdname create_elevation_mask
#' @aliases create_elevation_mask,stars-method
#' @usage \S4method{create_elevation_mask}{stars}(dem,elevation_range,cutoff,tolerance)
methods::setMethod(
  "create_elevation_mask",
  methods::signature(dem = "stars"),
  function(
    dem,
    elevation_range,
    cutoff = c("binary", "linear", "negative_exponential", "exponential"),
    tolerance = NULL
  ) {
    labels <- unlist(lapply(stars::st_dimensions(dem), function(d) d$values))
    if(!all(is.na(band_limits(c(names(dem), labels))$from))) {
      stop("Load elevation bands with terra::rast() instead of stars.", call. = FALSE)
    }

    assertthat::assert_that(
      is.numeric(elevation_range),
      length(elevation_range) == 2,
      all(is.finite(elevation_range)),
      elevation_range[1] <= elevation_range[2],
      msg = "elevation_range must be a finite numeric vector c(min, max)."
    )

    cutoff <- match.arg(
      cutoff,
      choices = c("binary", "linear", "negative_exponential", "exponential"),
      several.ok = FALSE
    )
    if(cutoff == "exponential") {
      cutoff <- "negative_exponential"
    }

    if(cutoff == "binary") {
      if(!is.null(tolerance)) {
        assertthat::assert_that(
          is.numeric(tolerance),
          length(tolerance) == 1,
          !is.na(tolerance),
          tolerance >= 0,
          msg = "tolerance must be a single non-negative numeric value."
        )
      }
    } else {
      assertthat::assert_that(
        !is.null(tolerance),
        is.numeric(tolerance),
        length(tolerance) == 1,
        is.finite(tolerance),
        tolerance > 0,
        msg = "tolerance must be a single positive numeric value for soft cutoffs."
      )
    }

    elev_min <- elevation_range[1]
    elev_max <- elevation_range[2]

    for(attr in names(dem)) {
      assertthat::assert_that(
        is.numeric(dem[[attr]]),
        msg = "All stars attributes must be numeric elevation values."
      )

      x <- dem[[attr]]

      if(cutoff == "binary") {
        out <- (x >= elev_min & x <= elev_max) * 1
        out[is.na(x)] <- NA_real_
        dem[[attr]] <- out
        next
      }

      out <- array(1, dim = dim(x), dimnames = dimnames(x))
      out[is.na(x)] <- NA_real_

      below <- !is.na(x) & x < elev_min
      above <- !is.na(x) & x > elev_max

      if(cutoff == "linear") {
        out[below] <- pmax(0, 1 - (elev_min - x[below]) / tolerance)
        out[above] <- pmax(0, 1 - (x[above] - elev_max) / tolerance)
      } else {
        out[below] <- exp(-(elev_min - x[below]) / tolerance)
        out[above] <- exp(-(x[above] - elev_max) / tolerance)
      }

      dem[[attr]] <- out
    }

    assertthat::assert_that(
      inherits(dem, "stars")
    )
    dem
  }
)

#' @name create_elevation_mask
#' @rdname create_elevation_mask
#' @aliases create_elevation_mask,ANY-method
#' @usage \S4method{create_elevation_mask}{ANY}(dem,elevation_range,cutoff,tolerance)
methods::setMethod(
  "create_elevation_mask",
  methods::signature(dem = "ANY"),
  function(
    dem,
    elevation_range,
    cutoff = c("binary", "linear", "negative_exponential", "exponential"),
    tolerance = NULL
  ) {
    stop(
      "dem must be a terra::SpatRaster or stars object.",
      call. = FALSE
    )
  }
)

#' Store a fine elevation model as elevation bands on a coarse grid
#'
#' @description
#' Prepare a fine digital elevation model (DEM), e.g. at 1 km, once for masking
#' many species on a coarser grid, e.g. at 25 km. Each output layer holds the
#' share of every coarse cell that lies in one elevation band.
#' \code{\link{create_elevation_mask}()} then builds the mask of a species from
#' the bands it needs, without reading the fine DEM again.
#'
#' @param dem A single-layer [`terra::SpatRaster`] or [`stars`] object with
#'   elevation values. Set the sea to \code{NA} first: sea stored as 0 counts as
#'   lowland.
#' @param template A [`terra::SpatRaster`] or [`stars`] object with the target
#'   grid, e.g. the species range.
#' @param breaks A [`numeric`] vector with the increasing edges of the bands, in
#'   the same units as \code{dem}. The default covers -100 to 8900 m in steps of
#'   25 m up to 1000 m, 50 m up to 2000 m and 100 m above. Use narrower bands
#'   for more detail, e.g. \code{seq(-100, 8900, by = 10)}.
#' @param outfile A writeable [`character`] path of a GeoTIFF to store the bands
#'   in. A missing \code{.tif} extension is added, and an existing file is
#'   overwritten.
#'
#' @returns A [`terra::SpatRaster`] with one layer per band, or nothing if
#'   \code{outfile} is given. Layers are named \code{elevation_<from>_<to>},
#'   e.g. \code{elevation_200_225}, and sum to 1 in every cell with elevation
#'   data. The format is marked with the tag
#'   \code{ibis_format = "elevation_bands"} (see [`terra::metags()`]).
#'
#' @details
#' Each band includes its lower edge, and the last band also its upper edge.
#' Elevations outside \code{breaks} are counted in the outermost band, with a
#' warning.
#'
#' If the limits of a species fall inside a band, the elevations in that band
#' are assumed to be evenly spread. Narrow bands matter most in flat areas,
#' where a single band can hold a large share of a cell.
#'
#' Multiplying the mask with coarse land-use shares assumes that land use and
#' elevation are independent within a cell. For a land-use share \eqn{a} and an
#' elevation share \eqn{b}, the true overlap lies between
#' \eqn{max(0, a + b - 1)} and \eqn{min(a, b)}.
#'
#' @examples
#' require(terra)
#' dem <- terra::rast(system.file("ex/elev.tif", package = "terra"))
#' coarse <- terra::aggregate(terra::rast(dem), 25)
#'
#' # Once: store the bands
#' file <- tempfile(fileext = ".tif")
#' create_elevation_bands(dem, coarse, breaks = seq(100, 600, 25), outfile = file)
#'
#' # For each species: share of every coarse cell between 330 and 470 m
#' bands <- terra::rast(file)
#' create_elevation_mask(bands, elevation_range = c(330, 470))
#'
#' @author Martin Jung
#' @keywords utils
#' @export
create_elevation_bands <- function(
    dem,
    template,
    breaks = c(seq(-100, 1000, 25), seq(1050, 2000, 50), seq(2100, 8900, 100)),
    outfile = NULL
) {
  dem <- as_time_rast(dem, "dem")
  template <- as_time_rast(template, "template")[[1]]
  assertthat::assert_that(
    terra::nlyr(dem) == 1,
    msg = "dem must have a single layer."
  )
  assertthat::assert_that(
    is.numeric(breaks),
    length(breaks) >= 2,
    all(is.finite(breaks)),
    all(diff(breaks) > 0),
    msg = "breaks must be at least two finite, increasing numeric values."
  )
  if(!is.null(outfile)) outfile <- check_outfile(outfile, nc = FALSE)

  # Reproject and crop once here, so that align_to() does not repeat it per band.
  if(!terra::same.crs(dem, template)) {
    dem <- terra::project(dem, terra::crs(template))
  }
  dem <- terra::crop(dem, template, snap = "out")

  dem_range <- as.numeric(terra::minmax(dem, compute = TRUE))
  assertthat::assert_that(
    all(is.finite(dem_range)),
    msg = "dem has no elevation values on the template grid."
  )
  if(dem_range[1] < min(breaks) || dem_range[2] > max(breaks)) {
    warning(
      "dem ranges from ", dem_range[1], " to ", dem_range[2],
      ". Values outside breaks are counted in the outermost band. ",
      "Set no-data values and sea depths to NA first.",
      call. = FALSE
    )
    dem <- st_clamp(dem, min(breaks), max(breaks))
    dem_range <- as.numeric(terra::minmax(dem, compute = TRUE))
  }

  from <- breaks[-length(breaks)]
  to <- breaks[-1]
  band_id <- terra::classify(
    dem, cbind(from, to, seq_along(from)),
    include.lowest = TRUE, right = FALSE
  )
  empty <- suppressMessages(align_to(dem * 0, template))
  out <- terra::rast(lapply(seq_along(from), function(i) {
    if(to[i] < dem_range[1] || from[i] > dem_range[2]) return(empty)
    suppressMessages(align_to((band_id == i) * 1, template))
  }))
  names(out) <- paste0("elevation_", from, "_", to)
  terra::metags(out) <- c(ibis_format = "elevation_bands")

  if(!is.null(outfile)) return(write_output(out, outfile))
  out
}

#' Elevation limits from the layer names of create_elevation_bands()
#'
#' @param x Layer names, e.g. "elevation_-100_-75".
#' @returns A list with the numeric limits \code{from} and \code{to}. Both are
#'   \code{NA} for names that are not elevation bands.
#' @noRd
band_limits <- function(x) {
  pattern <- "^elevation_(-?[0-9.]+)_(-?[0-9.]+)$"
  x[!grepl(pattern, x)] <- NA
  list(
    from = as.numeric(sub(pattern, "\\1", x)),
    to = as.numeric(sub(pattern, "\\2", x))
  )
}

#' Is a SpatRaster made by create_elevation_bands()?
#'
#' terra drops the tag when layers are selected, so the names are checked too.
#' @noRd
is_elevation_bands <- function(x) {
  "elevation_bands" %in% unlist(terra::metags(x)) ||
    !anyNA(band_limits(names(x))$from)
}

#' Elevation mask from the layers of create_elevation_bands()
#'
#' Each band is weighted by its mean suitability, so bands that are only partly
#' suitable count partly. Only layers with a weight above 0 are read.
#' @noRd
mask_from_bands <- function(bands, elevation_range, cutoff, tolerance) {
  limits <- band_limits(names(bands))
  from <- limits$from
  to <- limits$to
  assertthat::assert_that(
    !anyNA(from),
    msg = "Elevation bands need their original layer names (elevation_<from>_<to>)."
  )

  # 100 evenly spaced elevations (rows) in each band (columns)
  elev <- outer((seq_len(100) - 0.5) / 100, to - from) + rep(from, each = 100)
  suitability <- create_elevation_mask(
    terra::rast(elev), elevation_range, cutoff, tolerance
  )
  weights <- colMeans(terra::as.matrix(suitability, wide = TRUE))
  needed <- which(weights > 0)
  if(length(needed) == 0 && elevation_range[1] == elevation_range[2]) {
    stop("elevation_range has no width, so no share of a band is suitable.",
         call. = FALSE)
  }

  out <- if(length(needed) > 0) {
    sum(bands[[needed]] * weights[needed])
  } else {
    bands[[1]] * 0
  }
  # Bands stored in single precision can sum to slightly more than 1.
  out <- st_clamp(out, 0, 1)
  names(out) <- "elevation_mask"
  out
}

#' Apply an elevation suitability mask to a species projection
#'
#' @description
#' Align an elevation suitability mask to a species projection and multiply the
#' species values by the mask. The output follows the class, geometry, layer
#' count, and temporal dimension of \code{species_projection}.
#'
#' @param elevation_mask A [`terra::SpatRaster`] or [`stars`] object containing
#'   suitability weights in \code{[0, 1]}, typically from
#'   \code{\link{create_elevation_mask}()}.
#' @param species_projection A [`terra::SpatRaster`] or [`stars`] species
#'   projection to be masked.
#'
#' @returns A masked species projection with the same class as
#'   \code{species_projection}.
#'
#' @details
#' The mask is reprojected, cropped, and resampled to the species grid when
#' needed. Static masks are repeated across temporal species projections. When
#' both inputs are same-class temporal objects, mask time steps are aligned to
#' the species projection with \code{\link{align_temporal}()}.
#'
#' @examples
#' require(terra)
#' species <- terra::rast(nrow = 1, ncol = 3, vals = c(0.2, 0.6, 1))
#' mask <- terra::rast(nrow = 1, ncol = 3, vals = c(0, 0.5, 1))
#' apply_elevation_mask(mask, species)
#'
#' @author Martin Jung
#' @keywords utils
#' @export
apply_elevation_mask <- function(elevation_mask, species_projection) {
  mask_is_raster <- inherits(elevation_mask, "SpatRaster")
  mask_is_stars <- inherits(elevation_mask, "stars")
  species_is_raster <- inherits(species_projection, "SpatRaster")
  species_is_stars <- inherits(species_projection, "stars")

  assertthat::assert_that(
    mask_is_raster || mask_is_stars,
    species_is_raster || species_is_stars,
    msg = "elevation_mask and species_projection must be SpatRaster or stars objects."
  )

  if(species_is_stars) {
    assertthat::assert_that(
      length(species_projection) == 1,
      msg = "species_projection stars objects must have one attribute."
    )
    species_dims <- stars::st_dimensions(species_projection)
    species_time_dim <- which(names(species_dims) %in% c("time", "Time"))
    if(length(species_time_dim) > 1) {
      stop("species_projection has more than one time dimension.", call. = FALSE)
    }
    if(length(species_time_dim) == 1) {
      names(species_dims)[species_time_dim] <- "time"
      stars::st_dimensions(species_projection) <- species_dims
    }
  }

  if(mask_is_stars) {
    mask_dims <- stars::st_dimensions(elevation_mask)
    mask_time_dim <- which(names(mask_dims) %in% c("time", "Time"))
    if(length(mask_time_dim) > 1) {
      stop("elevation_mask has more than one time dimension.", call. = FALSE)
    }
    if(length(mask_time_dim) == 1) {
      names(mask_dims)[mask_time_dim] <- "time"
      stars::st_dimensions(elevation_mask) <- mask_dims
    }
  }

  if(mask_is_stars && species_is_stars &&
     "time" %in% names(stars::st_dimensions(elevation_mask)) &&
     "time" %in% names(stars::st_dimensions(species_projection))) {
    mask_time <- stars::st_get_dimension_values(elevation_mask, "time")
    species_time <- stars::st_get_dimension_values(species_projection, "time")
    if(length(mask_time) != length(species_time) ||
       !identical(as.character(mask_time), as.character(species_time))) {
      elevation_mask <- align_temporal(elevation_mask, species_projection)
    }
  }
  if(mask_is_raster && species_is_raster) {
    mask_time <- terra::time(elevation_mask)
    species_time <- terra::time(species_projection)
    mask_has_time <- terra::nlyr(elevation_mask) > 1 &&
      length(mask_time) == terra::nlyr(elevation_mask) && any(!is.na(mask_time))
    species_has_time <- terra::nlyr(species_projection) > 1 &&
      length(species_time) == terra::nlyr(species_projection) && any(!is.na(species_time))
    if(mask_has_time && species_has_time &&
       (length(mask_time) != length(species_time) ||
        !identical(as.character(mask_time), as.character(species_time)))) {
      elevation_mask <- align_temporal(elevation_mask, species_projection)
    }
  }

  species_rast <- if(species_is_stars) {
    terra::rast(species_projection)
  } else {
    species_projection
  }
  mask_rast <- if(mask_is_stars) {
    terra::rast(elevation_mask)
  } else {
    elevation_mask
  }

  mask_rast <- align_to(mask_rast, species_rast, "elevation_mask")

  mask_range <- terra::global(mask_rast, "range", na.rm = TRUE)
  assertthat::assert_that(
    all(mask_range[["min"]] >= 0),
    all(mask_range[["max"]] <= 1),
    msg = "elevation_mask must contain suitability weights in [0, 1]."
  )

  species_time <- terra::time(species_rast)
  if(terra::nlyr(mask_rast) == 1 && terra::nlyr(species_rast) > 1) {
    mask_rast <- do.call(c, rep(list(mask_rast), terra::nlyr(species_rast)))
    if(length(species_time) == terra::nlyr(species_rast) && any(!is.na(species_time))) {
      terra::time(mask_rast) <- species_time
    }
  } else if(terra::nlyr(mask_rast) != terra::nlyr(species_rast)) {
    stop(
      "elevation_mask must have one layer or the same temporal layers as species_projection.",
      call. = FALSE
    )
  }

  out <- species_rast * mask_rast
  names(out) <- names(species_rast)
  if(length(species_time) == terra::nlyr(out) && any(!is.na(species_time))) {
    terra::time(out) <- species_time
  }

  if(species_is_stars) {
    out <- stars::st_as_stars(out, crs = sf::st_crs(species_projection))
    stars::st_dimensions(out) <- stars::st_dimensions(species_projection)
    names(out) <- names(species_projection)
  }

  out
}
