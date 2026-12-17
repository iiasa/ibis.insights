#' Apply temporal discount to land-use layers based on an age variable
#'
#' @description
#' This function applies a temporal discount to land-use or habitat layers based
#' on a corresponding age or maturity variable. The age variable is always
#' connected to the layer being discounted (e.g. forest age linked to forest
#' fraction) and represents increasing habitat value over time.
#'
#' Newly established habitat (low age) does not provide full habitat value.
#' Three maturity parameterizations are supported:
#'
#' \strong{Target-age parameterization} (default): use this when the available
#' information is the age at which a land-use class should reach a chosen
#' fraction of its full habitat value. The \code{target_age} parameter is the
#' age at which habitat reaches \code{target} of its full value:
#'
#' \deqn{H_{\mathrm{eff}} = H \times [1 - (1 - p)^{a / a_p}]}{H_eff = H * (1 - (1 - p)^(a / a_p))}
#'
#' where \eqn{H} is the land-use value, \eqn{a} is the cell age,
#' \eqn{a_p} is \code{target_age}, and \eqn{p} is \code{target}. Internally,
#' this is equivalent to deriving the per-age discount rate:
#'
#' \deqn{d = 1 - (1 - p)^{1 / a_p}}{d = 1 - (1 - p)^(1 / a_p)}
#'
#' and applying:
#'
#' \deqn{H_{\mathrm{eff}} = H \times [1 - (1 - d)^a]}{H_eff = H * (1 - (1 - d)^a)}
#'
#' This requires a land-use layer and an age or maturity layer for the same
#' land-use class, with \code{age} and \code{target_age} in the same time unit.
#'
#' \strong{Timescale parameterization}: use this when the input age represents
#' habitat age or time since transition into suitable land use, and a species-
#' or group-specific establishment/maturation timescale is available as
#' \code{tau}:
#'
#' \deqn{Q = 1 - \exp(-a / \tau)}{Q = 1 - exp(-a / tau)}
#'
#' \deqn{H_{\mathrm{eff}} = H \times Q}{H_eff = H * Q}
#'
#' This requires a habitat or suitable land-use layer, a matching
#' \code{habitat_age} layer supplied as \code{age}, and \code{tau} in the same
#' time unit as \code{age}. When \code{tau} is supplied, \code{target_age} and
#' \code{target} are ignored. The target-age and timescale parameterizations
#' describe the same curve family, with
#' \eqn{\tau = -a_p / \log(1 - p)}.
#'
#' \strong{Smoothed-threshold parameterization}: use this when establishment
#' quality should transition smoothly around a threshold age. Supply \code{a50},
#' the habitat age at which establishment quality reaches \code{0.5}, and
#' \code{k}, the slope or steepness of the transition:
#'
#' \deqn{Q_{i,t} = \frac{1}{1 + \exp[-k_s(a_{i,t} - a_{50,s})]}}{Q_i,t = 1 / (1 + exp(-k * (a_i,t - a50)))}
#'
#' \deqn{H_{\mathrm{eff}} = H \times Q}{H_eff = H * Q}
#'
#' This requires a habitat or suitable land-use layer, a matching habitat-age
#' or time-since-transition layer supplied as \code{age}, \code{a50} in the
#' same time unit as \code{age}, and \code{k} in the inverse of that time unit.
#' When \code{a50} and \code{k} are supplied, \code{target_age} and
#' \code{target} are ignored. The \code{tau} and smoothed-threshold
#' parameterizations are mutually exclusive.
#'
#' \strong{Starting value and ceiling}: in all three forms the maturity factor
#' \eqn{Q} can be rescaled to start at \code{q0} and level off at \code{qmax}:
#'
#' \deqn{Q^* = q_0 + (q_{max} - q_0) \times Q}{Q* = q0 + (qmax - q0) * Q}
#'
#' \code{q0} is the value new habitat already provides (e.g. restored sites
#' often start at around a tenth of reference value), and \code{qmax} the
#' share of reference value that is eventually reached (restored sites often
#' stay below reference). With \code{q0} and \code{qmax}, \code{target} is
#' the share of the way from \code{q0} to \code{qmax}, not of full value.
#' The defaults \code{q0 = 0} and \code{qmax = 1} leave the factor unchanged.
#'
#' With the defaults \code{q0 = 0} and \code{qmax = 1}:
#' \itemize{
#'   \item In the target-age and timescale forms, at \code{age = 0}: the
#'     factor is \code{0} -- no habitat value for brand-new land-use.
#'   \item In the target-age form, at \code{age = target_age}: the factor is
#'     \code{target}, e.g. \code{0.95} by default.
#'   \item In the timescale form, at \code{age = tau}: the factor is
#'     \code{1 - exp(-1)}, about \code{0.63}.
#'   \item In the smoothed-threshold form, at \code{age = a50}: the factor is
#'     \code{0.5}; \code{k} controls how abruptly values move from low to high.
#'   \item As \code{age} increases: the factor approaches \code{1} -- mature
#'     habitat reaches full value.
#' }
#'
#' @param lu A [`SpatRaster`] or temporal [`stars`] object of the land-use
#'   variable (e.g. forest fraction or area). Can be single or multi-layer.
#' @param age A [`SpatRaster`] or temporal [`stars`] object of the
#'   corresponding age or maturity variable (values \code{>= 0}).
#'   Must match \code{lu} in number of layers / time steps.
#' @param target_age A single positive [`numeric`] age at which habitat reaches
#'   \code{target} of full value. Used only when \code{tau = NULL} and
#'   \code{a50 = NULL}. Default: \code{20}.
#' @param target A single [`numeric`] target maturity value strictly between
#'   \code{0} and \code{1}. Used only when \code{tau = NULL} and
#'   \code{a50 = NULL}. Default: \code{0.95}.
#' @param tau Optional single positive [`numeric`] establishment/maturation
#'   timescale. If supplied, the maturity factor is calculated as
#'   \code{1 - exp(-age / tau)} and \code{target_age} / \code{target} are
#'   ignored.
#' @param a50 Optional single non-negative [`numeric`] threshold age at which
#'   establishment quality reaches \code{0.5}. Must be supplied together with
#'   \code{k}. Mutually exclusive with \code{tau}.
#' @param k Optional single positive [`numeric`] slope or steepness parameter
#'   for the smoothed-threshold parameterization. Must be supplied together with
#'   \code{a50}.
#' @param q0 A single [`numeric`] in \code{[0, qmax]}: the starting value of the
#'   maturity factor (lower asymptote in the smoothed-threshold form).
#'   Default: \code{0}.
#' @param qmax A single [`numeric`] in \code{(0, 1]}: the ceiling of the
#'   maturity factor reached at high age. Default: \code{1}.
#' @returns A discounted version of \code{lu} in the same format as the input.
#' @author Martin Jung
#' @importClassesFrom terra SpatRaster
#' @importFrom ibis.iSDM is.Raster
#' @examples
#' require(terra)
#' # Load package example rasters
#' range <- terra::rast(system.file(
#'   "extdata/example_range.tif", package = "ibis.insights", mustWork = TRUE
#' ))
#' lu <- terra::rast(system.file(
#'   "extdata/Grassland.tif", package = "ibis.insights", mustWork = TRUE
#' ))
#' lu <- lu / 10000
#'
#' # Use sparse vegetation as a simple proxy for habitat age/maturity.
#' # In real applications, use an age or maturity layer for the same land-use class.
#' age <- terra::rast(system.file(
#'   "extdata/Grassland.tif", package = "ibis.insights", mustWork = TRUE
#' ))
#' age <- age / 10000
#' age <- age * 20
#'
#' # Specify that habitat reaches 95% of full value at age 20.
#' lu_discounted <- insights_discount(lu, age, target_age = 20, target = 0.95)
#' # Alternative timescale form if tau is known directly:
#' lu_discounted_tau <- insights_discount(lu, age, tau = 20)
#' # Smoothed-threshold form:
#' lu_discounted_smooth <- insights_discount(lu, age, a50 = 10, k = 0.4)
#' # Start at 0.1 and level off at 0.9 of full value:
#' lu_discounted_bounded <- insights_discount(lu, age, tau = 20,
#'                                            q0 = 0.1, qmax = 0.9)
#' out1 <- insights_fraction(range = range, lu = lu)
#' out2 <- insights_fraction(range = range, lu = lu_discounted)
#' op <- graphics::par(mfrow = c(1, 2))
#' terra::plot(out1, main = "Original grassland")
#' terra::plot(out2, main = "Discounted grassland")
#' graphics::par(op)
#' @name insights_discount
#' @export
NULL

#' @name insights_discount
#' @rdname insights_discount
#' @exportMethod insights_discount
#' @export
methods::setGeneric(
  "insights_discount",
  signature = methods::signature("lu", "age"),
  function(lu, age, target_age = 20, target = 0.95, tau = NULL,
           a50 = NULL, k = NULL, q0 = 0, qmax = 1) {
    standardGeneric("insights_discount")
  })

# Maturity factor in [q0, qmax] for each age cell, for the chosen
# parameterization. Validates the parameters first.
maturity_factor <- function(age, target_age, target, tau, a50, k,
                            q0 = 0, qmax = 1) {
  assertthat::assert_that(
    is.numeric(q0), length(q0) == 1, is.finite(q0),
    is.numeric(qmax), length(qmax) == 1, is.finite(qmax),
    q0 >= 0, qmax > 0, qmax <= 1, q0 <= qmax,
    msg = "q0 and qmax must satisfy 0 <= q0 <= qmax <= 1 and qmax > 0!"
  )
  q0 + (qmax - q0) * maturity_curve(age, target_age, target, tau, a50, k)
}

# Unscaled maturity curve in [0, 1] for the chosen parameterization.
maturity_curve <- function(age, target_age, target, tau, a50, k) {
  assertthat::assert_that(
    is.null(tau) || is.null(a50),
    msg = "Use either tau or a50/k, not both!"
  )
  assertthat::assert_that(
    is.null(a50) == is.null(k),
    msg = "Both a50 and k must be supplied for smoothed threshold!"
  )
  if(!is.null(tau)) {
    assertthat::assert_that(
      is.numeric(tau), length(tau) == 1, is.finite(tau), tau > 0
    )
    return(1 - exp(-age / tau))
  }
  if(!is.null(a50)) {
    assertthat::assert_that(
      is.numeric(a50), length(a50) == 1, is.finite(a50), a50 >= 0,
      is.numeric(k), length(k) == 1, is.finite(k), k > 0
    )
    return(1 / (1 + exp(-k * (age - a50))))
  }
  assertthat::assert_that(
    is.numeric(target_age), length(target_age) == 1, is.finite(target_age),
    target_age > 0,
    is.numeric(target), length(target) == 1, is.finite(target),
    target > 0, target < 1
  )
  discount <- 1 - (1 - target)^(1 / target_age)
  1 - (1 - discount)^age
}

#' @name insights_discount
#' @rdname insights_discount
#' @aliases insights_discount,SpatRaster,SpatRaster-method
#' @usage \S4method{insights_discount}{SpatRaster,SpatRaster}(lu,age,target_age,target,tau,a50,k,q0,qmax)
methods::setMethod(
  "insights_discount",
  methods::signature(lu = "SpatRaster", age = "SpatRaster"),
  function(lu, age, target_age = 20, target = 0.95, tau = NULL,
           a50 = NULL, k = NULL, q0 = 0, qmax = 1) {
    check_bounds(age, 0, Inf, "Age values must be >= 0!")
    assertthat::assert_that(
      terra::nlyr(lu) == terra::nlyr(age),
      msg = "lu and age must have the same number of layers!"
    )
    age <- align_to(age, lu, "age layer(s)")

    # Layer i of lu is discounted by layer i of age.
    out <- lu * maturity_factor(age, target_age, target, tau, a50, k,
                                q0, qmax)

    # Preserve names and time attributes from original
    names(out) <- names(lu)
    if(has_time(lu)) out <- copy_time(out, lu)
    out
  }
)

# Shared body of the methods with a stars input: convert to terra, repeat a
# static age layer over the time steps of lu (or align temporal ages), apply
# the SpatRaster method, and convert back to stars if lu was stars.
discount_via_terra <- function(lu, age, target_age = 20, target = 0.95,
                               tau = NULL, a50 = NULL, k = NULL,
                               q0 = 0, qmax = 1) {
  lu_r <- as_time_rast(lu, "lu")
  # Several stars attributes are land-use classes: sum them per time step.
  if(inherits(lu, "stars") && length(lu) > 1) lu_r <- collapse_layers(lu_r)
  age_r <- as_time_rast(age, "age")

  n <- terra::nlyr(lu_r)
  if(terra::nlyr(age_r) == 1 && n > 1) {
    age_r <- rep(age_r, n)
    if(has_time(lu_r)) age_r <- copy_time(age_r, lu_r)
  } else if(has_time(age_r) && has_time(lu_r) &&
            !identical(as.character(terra::time(age_r)),
                       as.character(terra::time(lu_r)))) {
    age_r <- align_temporal(age_r, lu_r)
  }

  out <- insights_discount(lu_r, age_r, target_age = target_age,
                           target = target, tau = tau, a50 = a50, k = k,
                           q0 = q0, qmax = qmax)
  if(!inherits(lu, "stars")) return(out)
  as_stars_like(out, lu, name = if(length(lu) == 1) names(lu) else "lu")
}

#' @name insights_discount
#' @rdname insights_discount
#' @aliases insights_discount,SpatRaster,stars-method
#' @usage \S4method{insights_discount}{SpatRaster,stars}(lu,age,target_age,target,tau,a50,k,q0,qmax)
methods::setMethod(
  "insights_discount",
  methods::signature(lu = "SpatRaster", age = "stars"),
  discount_via_terra
)

#' @name insights_discount
#' @rdname insights_discount
#' @aliases insights_discount,stars,SpatRaster-method
#' @usage \S4method{insights_discount}{stars,SpatRaster}(lu,age,target_age,target,tau,a50,k,q0,qmax)
methods::setMethod(
  "insights_discount",
  methods::signature(lu = "stars", age = "SpatRaster"),
  discount_via_terra
)

#' @name insights_discount
#' @rdname insights_discount
#' @aliases insights_discount,stars,stars-method
#' @usage \S4method{insights_discount}{stars,stars}(lu,age,target_age,target,tau,a50,k,q0,qmax)
methods::setMethod(
  "insights_discount",
  methods::signature(lu = "stars", age = "stars"),
  discount_via_terra
)
