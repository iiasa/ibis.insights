#' Apply InSiGHTS with fractional land-use data
#'
#' @description
#' Apply an area-of-habitat (AOH) refinement to a binary or fractional range
#' estimate using land-use or habitat layers expressed as fractions. Use this
#' method when the land-use values represent cell shares or suitability weights
#' in the interval \code{[0, 1]}. For land-use inputs already expressed as area
#' per cell, use [`insights_area()`] instead.
#'
#' If \code{lu} has multiple land-use classes (layers or attributes), they are
#' summed before being applied to the range. This is useful when several land-use classes jointly
#' represent suitable habitat. Optional \code{other} layers can be supplied as
#' additional suitability or condition masks, but they must already be scaled to
#' \code{[0, 1]}; raw environmental layers such as elevation should be converted
#' to a suitability mask before calling this function.
#'
#' Inputs are reprojected, cropped, and resampled to the range grid when
#' needed.
#'
#' \strong{Time steps.} A temporal input is either a [`stars`] object with a
#' \code{time} (or \code{Time}) dimension, or a [`SpatRaster`] whose layers
#' carry time stamps set with [`terra::time()`]. Layers of \code{lu} that share
#' a time stamp are treated as land-use classes and summed; without time stamps
#' all layers are summed. When \code{range} and \code{lu} have different time
#' steps, \code{lu} is matched to the range time steps with
#' [`align_temporal()`]. A single-layer input is applied to every time step of
#' the other inputs.
#'
#' \strong{Output.} The result is a [`stars`] object if \code{range} or
#' \code{lu} is one, otherwise a [`SpatRaster`]. If \code{outfile} is supplied,
#' the extension is adjusted to \code{.tif} for [`SpatRaster`] output or
#' \code{.nc} for [`stars`] output. NetCDF output keeps the time axis and
#' requires the \pkg{ncdf4} package.
#'
#' Direct \code{ibis.iSDM} \code{DistributionModel} and
#' \code{BiodiversityScenario} methods use thresholded layers. Continuous
#' suitability projections should be extracted from \code{ibis.iSDM} as
#' \code{SpatRaster} or \code{stars} objects before calling this function.
#'
#' @note
#' This function does not infer species-habitat relationships from raw land-use
#' classes. Select, weight, or transform land-use and condition layers before
#' calling \code{insights_fraction()}.
#' @param range A [`SpatRaster`] or temporal [`stars`] object describing the estimated distribution of a
#' biodiversity feature (e.g. species). Values must be binary or fractional in \code{[0, 1]}.
#' Alternatively a \code{DistributionModel} or \code{BiodiversityScenario}
#' fitted with \code{ibis.iSDM} package can be supplied.
#' @param lu A [`SpatRaster`] or temporal [`stars`] object of the future land-use fractions to be applied to the range.
#' **Each layer has to be in fractional units between 0 and 1.** Layers sharing a time stamp (or all layers, without time stamps) are summed.
#' @param other Optional [`SpatRaster`] or temporal [`stars`] object describing additional suitable conditions for the species.
#' Values must already be suitability weights in \code{[0, 1]}.
#' @param outfile A writeable [`character`] of where the output should be written to. If missing, the function will return
#' a [`SpatRaster`] or [`stars`] object respectively. Missing \code{.tif} or \code{.nc} extensions are added as needed.
#' @param clamp A [`logical`] on whether \code{lu} and summed fractional suitability should be clamped to 0 and 1 beforehand (Default: \code{FALSE}).
#'
#' @returns Either a [`SpatRaster`] or temporal [`stars`] object or nothing if outputs are written directly to drive.
#' @author Martin Jung
#' @importClassesFrom terra SpatRaster
#' @importFrom ibis.iSDM is.Raster
#' @examples
#' require(terra)
#' # Load package example rasters
#' range <- terra::rast(system.file(
#'   "extdata/example_range.tif", package = "ibis.insights", mustWork = TRUE
#' ))
#' lu <- c(
#'   terra::rast(system.file(
#'     "extdata/Grassland.tif", package = "ibis.insights", mustWork = TRUE
#'   )),
#'   terra::rast(system.file(
#'     "extdata/Sparsely.vegetated.areas.tif", package = "ibis.insights", mustWork = TRUE
#'   ))
#' )
#'
#' # Convert example land-use layers to fractions between 0 and 1.
#' lu <- lu / 10000
#'
#' out <- insights_fraction(range = range, lu = lu, clamp = TRUE)
#' head(insights_summary(out))
#'
#' @references
#' * Rondinini, Carlo, and Piero Visconti. "Scenarios of large mammal loss in Europe for the 21st century." Conservation Biology 29, no. 4 (2015): 1028-1036.
#' * Visconti, Piero, Michel Bakkenes, Daniele Baisero, Thomas Brooks, Stuart HM Butchart, Lucas Joppa, Rob Alkemade et al. "Projecting global biodiversity indicators under future development scenarios." Conservation Letters 9, no. 1 (2016): 5-13.
#' @name insights_fraction
#' @export
NULL

#' @name insights_fraction
#' @rdname insights_fraction
#' @exportMethod insights_fraction
#' @export
methods::setGeneric(
  "insights_fraction",
  signature = methods::signature("range", "lu"),
  function(range, lu, other, outfile = NULL, clamp = FALSE) standardGeneric("insights_fraction"))

# All methods share one body: ibis.iSDM objects are reduced to their
# thresholded range, then the shared engine does the work.
insights_fraction_method <- function(range, lu, other, outfile = NULL, clamp = FALSE) {
  if(inherits(range, c("DistributionModel", "BiodiversityScenario"))) {
    range <- get_threshold(range)
  }
  insights_apply(range, lu, other = if(missing(other)) NULL else other,
                 outfile = outfile, clamp = clamp, type = "fraction")
}

#' @name insights_fraction
#' @rdname insights_fraction
#' @aliases insights_fraction,SpatRaster,SpatRaster-method
#' @usage \S4method{insights_fraction}{SpatRaster,SpatRaster}(range,lu,other,outfile,clamp)
methods::setMethod(
  "insights_fraction",
  methods::signature(range = "SpatRaster", lu = "SpatRaster"),
  insights_fraction_method
)

#' @name insights_fraction
#' @rdname insights_fraction
#' @aliases insights_fraction,SpatRaster,stars-method
#' @usage \S4method{insights_fraction}{SpatRaster,stars}(range,lu,other,outfile,clamp)
methods::setMethod(
  "insights_fraction",
  methods::signature(range = "SpatRaster", lu = "stars"),
  insights_fraction_method
)

#' @name insights_fraction
#' @rdname insights_fraction
#' @aliases insights_fraction,stars,stars-method
#' @usage \S4method{insights_fraction}{stars,stars}(range,lu,other,outfile,clamp)
methods::setMethod(
  "insights_fraction",
  methods::signature(range = "stars", lu = "stars"),
  insights_fraction_method
)

#' @name insights_fraction
#' @rdname insights_fraction
#' @aliases insights_fraction,stars,SpatRaster-method
#' @usage \S4method{insights_fraction}{stars,SpatRaster}(range,lu,other,outfile,clamp)
methods::setMethod(
  "insights_fraction",
  methods::signature(range = "stars", lu = "SpatRaster"),
  insights_fraction_method
)

#### Implementation for ibis.iSDM predictions and projections ####
#' @name insights_fraction
#' @rdname insights_fraction
#' @aliases insights_fraction,DistributionModel,ANY-method
#' @usage \S4method{insights_fraction}{DistributionModel,ANY}(range,lu,other,outfile,clamp)
methods::setMethod(
  "insights_fraction",
  methods::signature(range = "DistributionModel", lu = "ANY"),
  insights_fraction_method
)

#' @name insights_fraction
#' @rdname insights_fraction
#' @aliases insights_fraction,BiodiversityScenario,ANY-method
#' @usage \S4method{insights_fraction}{BiodiversityScenario,ANY}(range,lu,other,outfile,clamp)
methods::setMethod(
  "insights_fraction",
  methods::signature(range = "BiodiversityScenario", lu = "ANY"),
  insights_fraction_method
)
