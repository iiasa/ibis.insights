#' Harmonize and align temporal raster layers
#'
#' @description
#' Align the temporal dimension of a source raster-like object to the time steps
#' of a target object. For each target time step, \code{align_temporal()} selects
#' the most recent source time step that is less than or equal to it. Target
#' time steps earlier than the first source time step use the first source
#' layer.
#'
#' Before alignment, time coordinates are harmonized to integer calendar years.
#' This supports common \code{stars} time dimensions stored as \code{Date},
#' \code{POSIXct}, numeric day offsets from 1970-01-01, or \code{units} values
#' such as \code{"days since 1970-01-01"}. For \code{terra::SpatRaster}
#' objects, the output time is written with \code{tstep = "years"}. For
#' \code{stars} objects, the \code{time} dimension values are returned as
#' \code{units} in \code{"years"}.
#'
#' @param source A \code{\link[terra:SpatRaster]{terra::SpatRaster}} or
#'   \code{\link{stars}} object providing the values to align.
#' @param target A \code{\link[terra:SpatRaster]{terra::SpatRaster}} or
#'   \code{\link{stars}} object providing the target time steps. It must be the
#'   same object type as \code{source}.
#' @param unit A single \code{character} value describing the harmonized time
#'   unit. Currently only \code{"years"} is supported.
#'
#' @returns An object of the same class as \code{source}, with temporal layers
#'   selected from \code{source} and time coordinates matching the harmonized
#'   target time steps.
#'
#' @details
#' \code{align_temporal()} is implemented as an S4 generic with methods for
#' \code{SpatRaster,SpatRaster} and \code{stars,stars} inputs. It is useful when
#' a range or environmental raster is available at coarser time steps than a
#' land-use or scenario raster. The function implements a "previous value
#' carried forward" alignment: a target year of 2035 will use a source layer
#' from 2030 when the next source layer is 2040.
#'
#' For \code{stars} inputs, a time dimension named \code{Time} is normalized to
#' \code{time}. The function does not alter spatial dimensions, attributes,
#' coordinate reference systems, or cell values beyond selecting/repeating
#' temporal slices.
#'
#' @examples
#' require(terra)
#'
#' source <- terra::rast(nrow = 1, ncol = 1, nlyr = 3, vals = c(10, 20, 30))
#' terra::time(source) <- as.Date(c("2000-01-01", "2010-01-01", "2020-01-01"))
#'
#' target <- terra::rast(nrow = 1, ncol = 1, nlyr = 4, vals = 1)
#' terra::time(target) <- as.Date(c("1995-01-01", "2005-01-01",
#'                                  "2015-01-01", "2025-01-01"))
#'
#' align_temporal(source, target)
#'
#' @author Martin Jung
#' @keywords utils
#' @name align_temporal
#' @export
NULL

#' @name align_temporal
#' @rdname align_temporal
#' @exportMethod align_temporal
#' @export
methods::setGeneric(
  "align_temporal",
  signature = methods::signature("source", "target"),
  function(source, target, unit = "years") standardGeneric("align_temporal")
)

#' @name align_temporal
#' @rdname align_temporal
#' @aliases align_temporal,SpatRaster,SpatRaster-method
#' @usage \S4method{align_temporal}{SpatRaster,SpatRaster}(source,target,unit)
methods::setMethod(
  "align_temporal",
  methods::signature(source = "SpatRaster", target = "SpatRaster"),
  function(source, target, unit = "years") {
    assertthat::assert_that(
      is.character(unit),
      length(unit) == 1,
      msg = "unit must be a single character value."
    )
    unit <- match.arg(unit, choices = "years")

    source_time <- to_years(terra::time(source), "source")
    target_time <- to_years(terra::time(target), "target")
    source_key <- as.numeric(source_time)
    target_key <- as.numeric(target_time)

    source_order <- order(source_key)
    if(!identical(source_order, seq_along(source_order))) {
      source <- source[[source_order]]
      source_time <- source_time[source_order]
      source_key <- as.numeric(source_time)
    }

    idx <- findInterval(target_key, source_key)
    idx[idx == 0] <- 1

    out <- source[[idx]]
    terra::time(out, tstep = "years") <- as.integer(as.numeric(target_time))
    out
  }
)

#' @name align_temporal
#' @rdname align_temporal
#' @aliases align_temporal,stars,stars-method
#' @usage \S4method{align_temporal}{stars,stars}(source,target,unit)
methods::setMethod(
  "align_temporal",
  methods::signature(source = "stars", target = "stars"),
  function(source, target, unit = "years") {
    assertthat::assert_that(
      is.character(unit),
      length(unit) == 1,
      msg = "unit must be a single character value."
    )
    unit <- match.arg(unit, choices = "years")

    source_dims <- stars::st_dimensions(source)
    source_time_dim <- which(names(source_dims) %in% c("time", "Time"))
    if(length(source_time_dim) == 0) {
      stop("source must have a time dimension named 'time' or 'Time'.", call. = FALSE)
    }
    if(length(source_time_dim) > 1) {
      stop("source has more than one time dimension.", call. = FALSE)
    }
    names(source_dims)[source_time_dim] <- "time"
    stars::st_dimensions(source) <- source_dims

    target_dims <- stars::st_dimensions(target)
    target_time_dim <- which(names(target_dims) %in% c("time", "Time"))
    if(length(target_time_dim) == 0) {
      stop("target must have a time dimension named 'time' or 'Time'.", call. = FALSE)
    }
    if(length(target_time_dim) > 1) {
      stop("target has more than one time dimension.", call. = FALSE)
    }
    names(target_dims)[target_time_dim] <- "time"
    stars::st_dimensions(target) <- target_dims

    source_time <- to_years(stars::st_get_dimension_values(source, "time"), "source")
    target_time <- to_years(stars::st_get_dimension_values(target, "time"), "target")
    source_key <- as.numeric(source_time)
    target_key <- as.numeric(target_time)

    source_order <- order(source_key)
    if(!identical(source_order, seq_along(source_order))) {
      source_idx <- rep(list(TRUE), length(stars::st_dimensions(source)))
      names(source_idx) <- names(stars::st_dimensions(source))
      source_idx[["time"]] <- source_order
      source <- do.call(`[`, c(list(source, TRUE), unname(source_idx), drop = FALSE))
      source_time <- source_time[source_order]
      source_key <- as.numeric(source_time)
    }

    idx <- findInterval(target_key, source_key)
    idx[idx == 0] <- 1

    source_idx <- rep(list(TRUE), length(stars::st_dimensions(source)))
    names(source_idx) <- names(stars::st_dimensions(source))
    source_idx[["time"]] <- idx
    out <- do.call(`[`, c(list(source, TRUE), unname(source_idx), drop = FALSE))

    stars::st_set_dimensions(out, "time", values = target_time)
  }
)

#' @name align_temporal
#' @rdname align_temporal
#' @aliases align_temporal,ANY,ANY-method
#' @usage \S4method{align_temporal}{ANY,ANY}(source,target,unit)
methods::setMethod(
  "align_temporal",
  methods::signature(source = "ANY", target = "ANY"),
  function(source, target, unit = "years") {
    stop(
      "source and target must both be stars objects or both be terra::SpatRaster objects.",
      call. = FALSE
    )
  }
)
