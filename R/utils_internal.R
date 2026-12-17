# Internal helpers shared by the InSiGHTS functions. None are exported.
#
# All raster work is done in terra. stars inputs are converted once with
# as_time_rast() and results are converted back with as_stars_like().

#' Convert time values to integer calendar years
#'
#' Supports Date, POSIXct, numeric years, numeric day offsets from 1970-01-01
#' and units such as "days since 1970-01-01" or "years since 850-01-01".
#' @param vals Time values.
#' @param time_name Name used in error messages.
#' @returns Integer years as a units object in "years".
#' @noRd
to_years <- function(vals, time_name) {
  if(is.null(vals) || length(vals) == 0 || all(is.na(vals))) {
    stop(time_name, " must have non-missing time values.", call. = FALSE)
  }
  if(any(is.na(vals))) {
    stop(time_name, " time values must not contain missing values.", call. = FALSE)
  }

  if(inherits(vals, "units")) {
    unit_str <- tolower(trimws(paste(units::deparse_unit(vals), collapse = " ")))
    base_unit <- sub("\\s+since\\s+.*$", "", unit_str)
    year_units <- c("year", "years", "yr", "yrs", "a")

    if(unit_str %in% year_units) {
      years <- as.numeric(vals)
    } else if(base_unit == unit_str) {
      stop(
        time_name,
        " units must be year-based or include an epoch such as ",
        "'days since 1970-01-01'.",
        call. = FALSE
      )
    } else if(base_unit %in% c(year_units, "month", "months")) {
      # udunits treats months and years as fixed lengths, which can land on
      # 31 December of the previous year, so step on the calendar instead.
      epoch <- as.POSIXct(units::set_units(0, unit_str, mode = "standard"))
      n_months <- floor(as.numeric(vals) * if(base_unit %in% year_units) 12 else 1)
      years <- lubridate::year(
        lubridate::add_with_rollback(epoch, lubridate::period(month = n_months))
      )
    } else {
      years <- tryCatch(
        lubridate::year(as.POSIXct(vals)),
        error = function(e) {
          stop(time_name, " has unsupported time unit: ", base_unit, call. = FALSE)
        }
      )
    }
  } else if(inherits(vals, c("Date", "POSIXt"))) {
    years <- lubridate::year(vals)
  } else if(is.numeric(vals)) {
    vals <- as.numeric(vals)
    whole_years <- abs(vals - round(vals)) < .Machine$double.eps^0.5

    if(all(vals >= 1000 & vals <= 9999 & whole_years)) {
      years <- round(vals)
    } else {
      years <- lubridate::year(lubridate::as_date(vals))
    }
  } else {
    stop(
      time_name,
      " has unsupported time values of class: ",
      paste(class(vals), collapse = ", "),
      call. = FALSE
    )
  }

  if(any(is.na(years))) {
    stop(time_name, " time values could not be converted to calendar years.", call. = FALSE)
  }

  units::set_units(as.integer(years), "years")
}

#' Does a SpatRaster carry a complete set of time stamps?
#' @noRd
has_time <- function(x) {
  terra::has.time(x) && !anyNA(terra::time(x))
}

#' Set time values on a SpatRaster with a given terra time step
#' @noRd
put_time <- function(x, tm, step) {
  terra::time(x, tstep = step) <- tm
  x
}

#' Copy the time stamps of one SpatRaster onto another
#' @noRd
copy_time <- function(x, from) {
  put_time(x, terra::time(from), terra::timeInfo(from)$step)
}

#' Convert a stars object to a SpatRaster that keeps its time stamps
#'
#' A SpatRaster is returned unchanged. For stars, every attribute becomes a
#' set of layers (one per time step), stacked attribute by attribute. Date and
#' POSIXct time values are kept exactly; any other time encoding (numeric
#' years, day offsets, units) is converted to calendar years.
#' @param x A SpatRaster or stars object.
#' @param what Argument name used in error messages.
#' @noRd
as_time_rast <- function(x, what = "input") {
  if(inherits(x, "SpatRaster")) return(x)
  if(!inherits(x, "stars")) {
    stop(what, " must be a SpatRaster or stars object.", call. = FALSE)
  }
  x <- stars::st_as_stars(x)
  dims <- stars::st_dimensions(x)
  extra <- setdiff(names(dims), attr(dims, "raster")$dimensions)
  if(length(extra) > 1) {
    stop(what, " has more than one non-spatial dimension (",
         paste(extra, collapse = ", "), ").", call. = FALSE)
  }
  tm <- NULL
  if(length(extra) == 1) {
    if(extra %in% c("time", "Time")) {
      tm <- stars::st_get_dimension_values(x, extra)
    }
    # terra cannot read every stars time encoding, so drop the values here
    # and set the time stamps on the SpatRaster below.
    x <- stars::st_set_dimensions(x, extra, values = NULL, names = "band")
  }
  out <- lapply(names(x), function(a) {
    if(inherits(x[[a]], "units")) x[[a]] <- units::drop_units(x[[a]])
    terra::rast(x[a])
  })
  out <- if(length(out) == 1) out[[1]] else do.call(c, out)
  if(!is.null(tm)) {
    tm <- rep(tm, length(names(x)))
    if(inherits(tm, "Date")) {
      out <- put_time(out, tm, "days")
    } else if(inherits(tm, "POSIXt")) {
      out <- put_time(out, as.POSIXct(tm), "seconds")
    } else {
      out <- put_time(out, as.integer(as.numeric(to_years(tm, what))), "years")
    }
  }
  out
}

#' Convert a SpatRaster result back to stars
#'
#' If \code{tmpl} is a stars object whose time dimension has as many steps as
#' \code{r} has layers, that original time dimension (e.g. with its Date
#' values) is used for the output.
#' @noRd
as_stars_like <- function(r, tmpl = NULL, name = "insights_suitability") {
  out <- stars::st_as_stars(r)
  if(inherits(tmpl, "stars")) {
    tdim <- intersect(names(stars::st_dimensions(tmpl)), c("time", "Time"))
    dims <- stars::st_dimensions(out)
    if(length(tdim) == 1 && length(dims) == 3 &&
       dim(out)[[3]] == dim(tmpl)[[tdim]]) {
      names(dims)[3] <- "time"
      dims[["time"]] <- stars::st_dimensions(tmpl)[[tdim]]
      stars::st_dimensions(out) <- dims
    }
  }
  names(out) <- name
  out
}

#' Sum layers within each time step
#'
#' Layers that share a time stamp (e.g. several land-use classes for one year)
#' are summed. Without time stamps all layers are summed into one.
#' @noRd
collapse_layers <- function(x) {
  if(terra::nlyr(x) == 1) return(x)
  if(!has_time(x)) return(sum(x, na.rm = TRUE))
  tm <- terra::time(x)
  if(!anyDuplicated(tm)) return(x)
  ut <- unique(tm)
  out <- terra::tapp(x, index = match(tm, ut), fun = "sum", na.rm = TRUE)
  put_time(out, ut, terra::timeInfo(x)$step)
}

#' Reproject, crop and resample a SpatRaster to a template grid
#'
#' Each step only runs when needed: resampling is skipped when cropping
#' alone already matches the template grid.
#' @noRd
align_to <- function(x, template, what = "layer") {
  x0 <- x
  if(!terra::same.crs(x, template)) {
    if(!nzchar(terra::crs(x)) || !nzchar(terra::crs(template))) {
      stop("Both ", what, " and the target grid need a CRS for reprojection.",
           call. = FALSE)
    }
    message("Reprojecting ", what, " to the target CRS.")
    x <- terra::project(x, terra::crs(template))
  }
  if(!terra::compareGeom(x, template, stopOnError = FALSE)) {
    x <- terra::crop(x, template)
    if(!terra::compareGeom(x, template, stopOnError = FALSE)) {
      message("Resampling ", what, " to the target grid.")
      x <- terra::resample(x, template, method = "average", threads = TRUE)
    }
  }
  if(has_time(x0)) x <- copy_time(x, x0)
  x
}

#' Stop unless all cell values lie between lower and upper
#'
#' Uses terra's cached min/max, so repeated checks on the same object are cheap.
#' @noRd
check_bounds <- function(x, lower = -Inf, upper = Inf, msg) {
  if(inherits(x, "stars")) {
    x <- stars::st_as_stars(x)
    # min()/max() are ~30x faster than range(na.rm = TRUE), which copies the array.
    mm <- suppressWarnings(vapply(names(x), function(a) {
      as.numeric(c(min(x[[a]], na.rm = TRUE), max(x[[a]], na.rm = TRUE)))
    }, numeric(2)))
  } else {
    mm <- terra::minmax(x, compute = TRUE)
  }
  if(!(all(mm[1, ] >= lower, na.rm = TRUE) && all(mm[2, ] <= upper, na.rm = TRUE))) {
    stop(msg, call. = FALSE)
  }
  invisible(x)
}

#' Check the output directory and add the expected file extension
#' @noRd
check_outfile <- function(outfile, nc) {
  assertthat::assert_that(
    is.character(outfile), length(outfile) == 1,
    dir.exists(dirname(outfile)),
    msg = "Output file directory does not exist!"
  )
  ext <- if(nc) "nc" else "tif"
  if(tolower(tools::file_ext(outfile)) != ext) outfile <- paste0(outfile, ".", ext)
  outfile
}

#' Write a SpatRaster to GeoTIFF or NetCDF (keeping its time axis)
#' @noRd
write_output <- function(x, outfile) {
  if(tolower(tools::file_ext(outfile)) == "nc") {
    if(!requireNamespace("ncdf4", quietly = TRUE)) {
      stop("Writing NetCDF output requires the 'ncdf4' package.", call. = FALSE)
    }
    terra::writeCDF(x, outfile, varname = "insights_suitability", overwrite = TRUE)
  } else {
    terra::writeRaster(x, outfile, overwrite = TRUE)
  }
  invisible(NULL)
}

#' Extract the thresholded range from an ibis.iSDM object
#'
#' A \code{DistributionModel} gives its threshold SpatRaster (the mean layer if
#' there are several); a \code{BiodiversityScenario} gives the
#' \code{"threshold"} attribute of its stars projection.
#' @noRd
get_threshold <- function(obj) {
  if(inherits(obj, "BiodiversityScenario")) {
    data <- obj$get_data()
    assertthat::assert_that(
      inherits(data, "stars"),
      msg = "No scenario projection found."
    )
    assertthat::assert_that(
      "threshold" %in% names(data),
      msg = paste(
        "No threshold in scenario projection.",
        "Call ibis.iSDM::threshold() before project() when using a scenario object directly."
      )
    )
    return(data["threshold"])
  }

  no_threshold <- paste(
    "No thresholded raster was found.",
    "Call ibis.iSDM::threshold() before using an ibis.iSDM object directly."
  )
  rasters <- obj$show_rasters()
  assertthat::assert_that(
    length(rasters) > 0,
    msg = "DistributionModel contains no raster predictions."
  )
  assertthat::assert_that(
    !ibis.iSDM::is.Waiver(obj$get_thresholdvalue()),
    is.numeric(obj$get_thresholdvalue()),
    msg = no_threshold
  )
  threshold_layer <- grep("threshold", rasters, value = TRUE, ignore.case = TRUE)
  assertthat::assert_that(length(threshold_layer) > 0, msg = no_threshold)
  if(length(threshold_layer) > 1) {
    warning("Multiple thresholded layers found. Using the first one.",
            call. = FALSE)
  }
  threshold <- obj$get_data(threshold_layer[1])
  if(inherits(threshold, "SpatRaster") && terra::nlyr(threshold) > 1) {
    mean_layer <- grep("mean", names(threshold), value = TRUE, ignore.case = TRUE)
    if(length(mean_layer) > 0) {
      threshold <- threshold[[mean_layer[1]]]
    } else {
      warning(
        "Multiple threshold layers found. No mean layer was available; using the first layer.",
        call. = FALSE
      )
      threshold <- threshold[[1]]
    }
  }
  threshold
}

#' Shared engine of insights_fraction() and insights_area()
#'
#' Steps: validate value ranges; if all inputs are single-attribute stars on
#' one grid, multiply them directly. Otherwise convert inputs to SpatRaster,
#' align land use and other layers to the range grid, sum classes within each
#' time step, align time steps, multiply, and write or return the result.
#' @param type "fraction" (lu between 0 and 1, clamp allowed) or "area" (lu >= 0).
#' @noRd
insights_apply <- function(range, lu, other = NULL, outfile = NULL,
                           clamp = FALSE, type = c("fraction", "area")) {
  type <- match.arg(type)
  assertthat::assert_that(
    is.null(outfile) || is.character(outfile),
    is.logical(clamp), length(clamp) == 1
  )
  inputs <- Filter(Negate(is.null), list(range = range, lu = lu, other = other))
  for(nm in names(inputs)) {
    if(!inherits(inputs[[nm]], c("SpatRaster", "stars"))) {
      stop(nm, " must be a SpatRaster or stars object.", call. = FALSE)
    }
  }
  if(inherits(range, "stars")) {
    assertthat::assert_that(length(range) == 1,
                            msg = "More than one layer in range found...?")
  }
  # Return stars when the range or land use came as stars (as in earlier versions).
  stars_out <- inherits(range, "stars") || inherits(lu, "stars")
  if(!is.null(outfile)) outfile <- check_outfile(outfile, nc = stars_out)

  # --- Validate value ranges --- #
  check_bounds(range, 0, 1, "Input range has to be in binary or fractional format [0, 1]!")
  assertthat::assert_that(
    if(inherits(range, "stars")) !is.na(sf::st_crs(range)) else nzchar(terra::crs(range)),
    msg = "Range has unspecified projection!"
  )
  if(type == "fraction") {
    if(clamp) lu <- st_clamp(lu, lb = 0, ub = 1)
    check_bounds(lu, 0, 1, "Supply fractional land-use layers in [0, 1] (or use clamp = TRUE)!")
  } else {
    check_bounds(lu, 0, Inf, "Supplied area layers need to be greater or equal to 0!")
  }
  if(!is.null(other)) {
    check_bounds(other, 0, 1, "Supply other layers with values between 0 and 1!")
  }

  # --- Fast path --- #
  # stars inputs that already share one grid and time axis are multiplied as
  # arrays: converting them to terra and back would cost far more.
  same_grid <- function(z) {
    if(!inherits(z, "stars") || length(z) != 1) return(FALSE)
    dz <- stars::st_dimensions(z)
    dr <- stars::st_dimensions(range)
    key <- c("offset", "delta", "values")
    identical(names(dz), names(dr)) && all(dim(z) == dim(range)) &&
      sf::st_crs(z) == sf::st_crs(range) &&
      all(vapply(names(dr), function(n) {
        isTRUE(all.equal(unclass(dz[[n]])[key], unclass(dr[[n]])[key]))
      }, logical(1)))
  }
  if(inherits(range, "stars") && same_grid(lu) && (is.null(other) || same_grid(other))) {
    # Grids are equal (checked above), so multiply the arrays: Ops.stars would
    # also reject harmless metadata differences such as integer vs double `to`.
    out <- range
    out[[1]] <- range[[1]] * lu[[1]]
    if(!is.null(other)) out[[1]] <- out[[1]] * other[[1]]
    names(out) <- "insights_suitability"
    if("Time" %in% names(stars::st_dimensions(out))) {
      out <- stars::st_set_dimensions(out, "Time", names = "time")
    }
    if(!is.null(outfile)) return(write_output(as_time_rast(out, "output"), outfile))
    return(out)
  }

  originals <- list(range = range, lu = lu, other = other)
  range <- as_time_rast(range, "range")
  lu <- as_time_rast(lu, "lu")
  if(!is.null(other)) other <- as_time_rast(other, "other")

  # --- Align to the range grid, then sum classes per time step --- #
  lu <- collapse_layers(align_to(lu, range, "land-use layer(s)"))
  if(type == "fraction" && clamp) lu <- st_clamp(lu, lb = 0, ub = 1)
  if(!is.null(other)) other <- collapse_layers(align_to(other, range, "other layer(s)"))

  # --- Align time steps --- #
  # The first multi-layer input (range, then lu, then other) sets the time
  # axis. Single-layer inputs are applied to every time step.
  layers <- Filter(Negate(is.null), list(range = range, lu = lu, other = other))
  multi <- names(Filter(function(z) terra::nlyr(z) > 1, layers))
  driver <- if(length(multi) > 0) multi[1] else "range"
  tmpl <- layers[[driver]]
  for(nm in setdiff(names(layers), driver)) {
    z <- layers[[nm]]
    if(terra::nlyr(z) > 1 && has_time(z) && has_time(tmpl) &&
       !identical(as.character(terra::time(z)), as.character(terra::time(tmpl)))) {
      z <- align_temporal(z, tmpl)
    }
    if(!terra::nlyr(z) %in% c(1, terra::nlyr(tmpl))) {
      stop(nm, " has ", terra::nlyr(z), " layers but ", driver, " has ",
           terra::nlyr(tmpl), ". Supply one layer or one per time step ",
           "(set terra::time() so time steps can be matched).", call. = FALSE)
    }
    layers[[nm]] <- z
  }

  # --- Apply --- #
  out <- layers$range * layers$lu
  if(!is.null(other)) out <- out * layers$other
  if(has_time(tmpl) && terra::nlyr(tmpl) == terra::nlyr(out)) out <- copy_time(out, tmpl)
  if(terra::nlyr(out) > 1) {
    labels <- if(has_time(out)) as.character(terra::time(out)) else seq_len(terra::nlyr(out))
    names(out) <- paste0("insights_suitability", "__", labels)
  } else {
    names(out) <- "insights_suitability"
  }

  # --- Write or return --- #
  if(!is.null(outfile)) return(write_output(out, outfile))
  if(stars_out) as_stars_like(out, originals[[driver]]) else out
}
