# Changelog

## ibis.insights 0.10

### New features

- [`create_elevation_bands()`](https://iiasa.github.io/ibis.insights/reference/create_elevation_bands.md)
  stores a fine elevation model once as the share of each coarse grid
  cell per elevation band.
  [`create_elevation_mask()`](https://iiasa.github.io/ibis.insights/reference/create_elevation_mask.md)
  accepts these bands and returns the share of each cell within a
  species’ elevation limits, without reading the fine data again.

### Bug fixes

- NetCDF output (`outfile = "*.nc"`) now keeps the time axis. Previously
  each time step was written as a separate `Band` variable without time.
- A temporal `SpatRaster` land-use input (several classes per time step,
  with
  [`terra::time()`](https://rspatial.github.io/terra/reference/time.html)
  set) is now summed within each time step. Previously all layers were
  summed into one, across time.
- `stars` range and land-use inputs on grids that differ only in their y
  extent no longer fail with a `st_dimensions<-` error; land use is
  aligned to the range grid.
- [`insights_summary()`](https://iiasa.github.io/ibis.insights/reference/insights_summary.md)
  on `stars` objects with numeric-year time no longer errors.
- [`relChangeSym()`](https://iiasa.github.io/ibis.insights/reference/relChangeSym.md)
  no longer stops when the baseline is 0. It returns `1` for gains and
  `NA` where both values are 0, so batch summaries with
  `symmetric = TRUE` keep running.
- [`align_temporal()`](https://iiasa.github.io/ibis.insights/reference/align_temporal.md)
  and `stars` time handling now read `"years since ..."` and
  `"months since ..."` time units on the calendar (via ‘lubridate’).
  Previously some steps after a leap year were assigned to the year
  before, and epochs with three-digit years (such as LUH2’s
  `"years since 850-01-01"`) failed.

### Changes

- [`insights_discount()`](https://iiasa.github.io/ibis.insights/reference/insights_discount.md)
  gains `q0` and `qmax` to set the starting value and ceiling of the
  maturity factor, for habitat that starts with some value or never
  fully recovers. Defaults (`0`, `1`) keep earlier results.
- [`insights_fraction()`](https://iiasa.github.io/ibis.insights/reference/insights_fraction.md)
  and
  [`insights_area()`](https://iiasa.github.io/ibis.insights/reference/insights_area.md)
  share one terra-based engine. `stars` inputs are converted once
  instead of slice by slice, and no progress bars are printed.
  Resampling is skipped when cropping alone matches the grids (about 2x
  faster when land use covers a slightly larger grid). `stars` inputs
  that share one grid are still multiplied directly. For the fastest
  NetCDF workflow, read files with
  [`terra::rast()`](https://rspatial.github.io/terra/reference/rast.html).
- Mismatched `stars` grids are now resampled with area-weighted
  averaging, as `SpatRaster` inputs always were, instead of nearest
  neighbour.
- [`insights_summary()`](https://iiasa.github.io/ibis.insights/reference/insights_summary.md)
  on `stars` objects returns the same columns as for `SpatRaster`
  objects; the extra `band` column is gone.
- [`insights_discount()`](https://iiasa.github.io/ibis.insights/reference/insights_discount.md)
  computes all layers at once and prints no progress bar.
- `ncdf4` is now suggested (for NetCDF output). `FNN` is no longer
  needed and `lubridate` is no longer imported.

## ibis.insights 0.9

- CRAN release with minor vignette fixes.

## ibis.insights 0.8

- Function to streamline creation of elevation masks
  ([`create_elevation_mask()`](https://iiasa.github.io/ibis.insights/reference/create_elevation_mask.md)).
- Temporal alignment function added
  ([`align_temporal()`](https://iiasa.github.io/ibis.insights/reference/align_temporal.md)).
- Multiple documentation fixes and pkgdown rendering added.
- [`insights_discount()`](https://iiasa.github.io/ibis.insights/reference/insights_discount.md)
  function now working on age to maturity/full condition
- Improved `ibis.iSDM` `DistributionModel` and `BiodiversityScenario`
  method coupling directly
  [`insights_fraction()`](https://iiasa.github.io/ibis.insights/reference/insights_fraction.md)
  and
  [`insights_area()`](https://iiasa.github.io/ibis.insights/reference/insights_area.md).
- [`insights_summary()`](https://iiasa.github.io/ibis.insights/reference/insights_summary.md)
  now reports standard relative change as a fraction in
  `relative_change`, matching the scale of `relative_change_sym`.

## ibis.insights 0.7

- New
  [`insights_discount()`](https://iiasa.github.io/ibis.insights/reference/insights_discount.md)
  function for land-use layers with an associated age or maturity
  variable (e.g. forest age). Discounts the effective land-use value
  based on the age variable so that newly established habitat does not
  count at full value immediately.
- [`insights_discount()`](https://iiasa.github.io/ibis.insights/reference/insights_discount.md)
  now lets users specify `target_age`, the age at which habitat reaches
  `target` value (default `0.95`), rather than requiring a direct
  discount rate.
- Progress bars for temporal processing implemented in
  [`insights_fraction()`](https://iiasa.github.io/ibis.insights/reference/insights_fraction.md),
  [`insights_area()`](https://iiasa.github.io/ibis.insights/reference/insights_area.md),
  and
  [`insights_discount()`](https://iiasa.github.io/ibis.insights/reference/insights_discount.md).

## ibis.insights 0.6

- Addition of
  [`insights_area()`](https://iiasa.github.io/ibis.insights/reference/insights_area.md)
  for land use layers that are not fractions.
- Support for flexible summary functions in
  [`insights_summary()`](https://iiasa.github.io/ibis.insights/reference/insights_summary.md).

## ibis.insights 0.5

- Helper functions to allow creating a derivate range from a given
  variable
  [`create_derivate_range()`](https://iiasa.github.io/ibis.insights/reference/create_derivate_range.md)
- Function to ‘clamp’ a given raster to a value range via
  [`st_clamp()`](https://iiasa.github.io/ibis.insights/reference/st_clamp.md).
- Parameter in
  [`insights_fraction()`](https://iiasa.github.io/ibis.insights/reference/insights_fraction.md)
  to automatically clamp.

## ibis.insights 0.4

- Bug fixes and more support for future clipping when `stars` is
  provided.

## ibis.insights 0.3

- Full ibis.iSDM scenario support

## ibis.insights 0.2

- Support of stars objects for suitable habitat and refinements

## ibis.insights 0.1

- Initial upload and basic functions
