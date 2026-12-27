# Store a fine elevation model as elevation bands on a coarse grid

Prepare a fine digital elevation model (DEM), e.g. at 1 km, once for
masking many species on a coarser grid, e.g. at 25 km. Each output layer
holds the share of every coarse cell that lies in one elevation band.
[`create_elevation_mask()`](https://iiasa.github.io/ibis.insights/reference/create_elevation_mask.md)
then builds the mask of a species from the bands it needs, without
reading the fine DEM again.

## Usage

``` r
create_elevation_bands(
  dem,
  template,
  breaks = c(seq(-100, 1000, 25), seq(1050, 2000, 50), seq(2100, 8900, 100)),
  outfile = NULL
)
```

## Arguments

- dem:

  A single-layer
  [`terra::SpatRaster`](https://rspatial.github.io/terra/reference/SpatRaster-class.html)
  or [`stars`](https://rdrr.io/r/graphics/stars.html) object with
  elevation values. Set the sea to `NA` first: sea stored as 0 counts as
  lowland.

- template:

  A
  [`terra::SpatRaster`](https://rspatial.github.io/terra/reference/SpatRaster-class.html)
  or [`stars`](https://rdrr.io/r/graphics/stars.html) object with the
  target grid, e.g. the species range.

- breaks:

  A [`numeric`](https://rdrr.io/r/base/numeric.html) vector with the
  increasing edges of the bands, in the same units as `dem`. The default
  covers -100 to 8900 m in steps of 25 m up to 1000 m, 50 m up to 2000 m
  and 100 m above. Use narrower bands for more detail, e.g.
  `seq(-100, 8900, by = 10)`.

- outfile:

  A writeable [`character`](https://rdrr.io/r/base/character.html) path
  of a GeoTIFF to store the bands in. A missing `.tif` extension is
  added, and an existing file is overwritten.

## Value

A
[`terra::SpatRaster`](https://rspatial.github.io/terra/reference/SpatRaster-class.html)
with one layer per band, or nothing if `outfile` is given. Layers are
named `elevation_<from>_<to>`, e.g. `elevation_200_225`, and sum to 1 in
every cell with elevation data. The format is marked with the tag
`ibis_format = "elevation_bands"` (see
[`terra::metags()`](https://rspatial.github.io/terra/reference/metags.html)).

## Details

Each band includes its lower edge, and the last band also its upper
edge. Elevations outside `breaks` are counted in the outermost band,
with a warning.

If the limits of a species fall inside a band, the elevations in that
band are assumed to be evenly spread. Narrow bands matter most in flat
areas, where a single band can hold a large share of a cell.

Multiplying the mask with coarse land-use shares assumes that land use
and elevation are independent within a cell. For a land-use share \\a\\
and an elevation share \\b\\, the true overlap lies between \\max(0, a +
b - 1)\\ and \\min(a, b)\\.

## Author

Martin Jung

## Examples

``` r
require(terra)
dem <- terra::rast(system.file("ex/elev.tif", package = "terra"))
coarse <- terra::aggregate(terra::rast(dem), 25)

# Once: store the bands
file <- tempfile(fileext = ".tif")
create_elevation_bands(dem, coarse, breaks = seq(100, 600, 25), outfile = file)

# For each species: share of every coarse cell between 330 and 470 m
bands <- terra::rast(file)
create_elevation_mask(bands, elevation_range = c(330, 470))
#> class       : SpatRaster
#> size        : 4, 4, 1  (nrow, ncol, nlyr)
#> resolution  : 0.2083333, 0.2083333  (x, y)
#> extent      : 5.741667, 6.575, 49.35833, 50.19167  (xmin, xmax, ymin, ymax)
#> coord. ref. : lon/lat WGS 84 (EPSG:4326)
#> source(s)   : memory
#> name        : elevation_mask
#> min value   :              0
#> max value   :       0.727306
```
