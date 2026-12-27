# Package index

## Apply insights

Refine range or suitability estimates with habitat, land-use, and
maturity layers.

- [`insights_fraction()`](https://iiasa.github.io/ibis.insights/reference/insights_fraction.md)
  : Apply InSiGHTS with fractional land-use data
- [`insights_area()`](https://iiasa.github.io/ibis.insights/reference/insights_area.md)
  : Apply InSiGHTS with continuous areal land-use data
- [`insights_discount()`](https://iiasa.github.io/ibis.insights/reference/insights_discount.md)
  : Apply temporal discount to land-use layers based on an age variable

## Summarize indicators

Convert refined habitat rasters into area totals or relative indicators.

- [`insights_summary()`](https://iiasa.github.io/ibis.insights/reference/insights_summary.md)
  : Summarize inSiGHTS into an index
- [`relChange()`](https://iiasa.github.io/ibis.insights/reference/relChange.md)
  : Relative change function
- [`relChangeSym()`](https://iiasa.github.io/ibis.insights/reference/relChangeSym.md)
  : Symmetric relative difference function

## Helper functions

- [`align_temporal()`](https://iiasa.github.io/ibis.insights/reference/align_temporal.md)
  : Harmonize and align temporal raster layers
- [`st_clamp()`](https://iiasa.github.io/ibis.insights/reference/st_clamp.md)
  : Clamp raster values to specific bounds
- [`create_derivate_range()`](https://iiasa.github.io/ibis.insights/reference/create_derivate_range.md)
  : Recreate a derivative variable based on their range
- [`create_elevation_bands()`](https://iiasa.github.io/ibis.insights/reference/create_elevation_bands.md)
  : Store a fine elevation model as elevation bands on a coarse grid
- [`create_elevation_mask()`](https://iiasa.github.io/ibis.insights/reference/create_elevation_mask.md)
  : Create an elevation suitability mask
- [`apply_elevation_mask()`](https://iiasa.github.io/ibis.insights/reference/apply_elevation_mask.md)
  : Apply an elevation suitability mask to a species projection
