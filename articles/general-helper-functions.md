# 3) Helper functions

Besides the main `insights_*()` functions, the package has a few helpers
for preparing inputs:

| Helper | What it does |
|----|----|
| [`create_elevation_mask()`](https://iiasa.github.io/ibis.insights/reference/create_elevation_mask.md) | Turns elevation into a 0–1 suitability mask from a species’ preferred elevation range. |
| [`apply_elevation_mask()`](https://iiasa.github.io/ibis.insights/reference/apply_elevation_mask.md) | Multiplies a species range or projection by such a mask. |
| [`create_elevation_bands()`](https://iiasa.github.io/ibis.insights/reference/create_elevation_bands.md) | Stores a fine elevation map as elevation bands on a coarse grid, to mask many species. |
| [`st_clamp()`](https://iiasa.github.io/ibis.insights/reference/st_clamp.md) | Keeps all values within bounds, e.g. `[0, 1]`. |
| [`align_temporal()`](https://iiasa.github.io/ibis.insights/reference/align_temporal.md) | Matches the time steps of one raster series to another. |
| [`create_derivate_range()`](https://iiasa.github.io/ibis.insights/reference/create_derivate_range.md) | Recovers the range of a predictor from derivative model terms (internal). |

[`create_elevation_mask()`](https://iiasa.github.io/ibis.insights/reference/create_elevation_mask.md),
[`apply_elevation_mask()`](https://iiasa.github.io/ibis.insights/reference/apply_elevation_mask.md),
[`st_clamp()`](https://iiasa.github.io/ibis.insights/reference/st_clamp.md)
and
[`align_temporal()`](https://iiasa.github.io/ibis.insights/reference/align_temporal.md)
accept both `terra` `SpatRaster` and `stars` objects and return the same
class they were given.

``` r

library(ibis.insights)
library(terra)
library(stars)
```

## Example data

We use the binary range and the grassland share that ship with the
package (grassland is stored as 0–10,000, so we divide by 10,000).

``` r

extdata <- function(file) {
  system.file("extdata", file, package = "ibis.insights", mustWork = TRUE)
}

range <- terra::rast(extdata("example_range.tif"))
grassland <- terra::rast(extdata("Grassland.tif")) / 10000
names(grassland) <- "grassland"

# Bounding box of the cells where range == 1, used to zoom maps.
range_extent <- terra::ext(terra::trim(terra::subst(range, 0, NA)))
```

For elevation and temperature we borrow two real predictors that ship
with `ibis.iSDM` (installed together with `ibis.insights`): the mean
elevation and the mean annual temperature of each 50 km cell in Europe.
We project both onto the 10 km grid of the range. Because they are 50 km
averages, mountain peaks are smoothed out; use finer data in real work.

``` r

ibis_predictor <- function(file) {
  path <- system.file("extdata/predictors", file, package = "ibis.iSDM", mustWork = TRUE)
  terra::mask(terra::project(terra::rast(path), range, method = "bilinear"), range)
}

elevation <- ibis_predictor("elevation_mean_50km.tif")
names(elevation) <- "elevation_m"

# Stored as degrees Celsius x 10.
temperature <- ibis_predictor("bio01_mean_50km.tif") / 10
names(temperature) <- "bio01"
```

## Elevation masks: `create_elevation_mask()`

Many species only live within a certain elevation band.
[`create_elevation_mask()`](https://iiasa.github.io/ibis.insights/reference/create_elevation_mask.md)
turns an elevation map into a suitability mask: 1 inside the preferred
band, lower values outside it. Three cutoffs are available:

- `"binary"`: 0 everywhere outside the band.
- `"linear"`: falls in a straight line from 1 at the edge of the band to
  0 at `tolerance` metres beyond it.
- `"negative_exponential"`: falls smoothly and never quite reaches 0; at
  `tolerance` metres beyond the band it is about 0.37.

Use the soft cutoffs when the published elevation limits of a species
are uncertain. `elevation_range` and `tolerance` use the units of the
elevation map, here metres.

First, where does our example species live? Elevations inside its range:

``` r

range_elevation <- terra::values(terra::mask(elevation, terra::subst(range, 0, NA)), na.rm = TRUE)
round(quantile(range_elevation, c(0.05, 0.5, 0.95)))
#>  5% 50% 95% 
#>  72 193 733
```

Half of the range lies below about 200 m and 95 % below about 730 m:
this is a lowland species. We assume it prefers elevations from sea
level up to 400 m, with an uncertainty of 200 m on the upper limit.

``` r

preferred <- c(0, 400)
tolerance <- 200
```

To see the three shapes, we apply them to a strip of elevations from 0
to 1,500 m:

``` r

profile_m <- seq(0, 1500, by = 10)
profile <- terra::rast(nrows = 1, ncols = length(profile_m), vals = profile_m)

profile_masks <- c(
  create_elevation_mask(profile, preferred, cutoff = "binary"),
  create_elevation_mask(profile, preferred, cutoff = "linear", tolerance = tolerance),
  create_elevation_mask(profile, preferred, cutoff = "negative_exponential", tolerance = tolerance)
)

cutoff_cols <- c("#1F6E8C", "#E07A1F", "#5B8E3E")
matplot(
  profile_m, terra::values(profile_masks),
  type = "l", lty = 1, lwd = 2, col = cutoff_cols,
  xlab = "Elevation (m)", ylab = "Suitability",
  main = "Preferred 0–400 m, tolerance 200 m"
)
legend(
  "topright",
  legend = c("binary", "linear", "negative_exponential"),
  col = cutoff_cols, lwd = 2, bty = "n"
)
```

![](general-helper-functions_files/figure-html/elevation-profile-1.png)

The same calls on the elevation map, zoomed in on the range. Mountains
such as the Carpathians drop out, fully with the binary cutoff and
gradually with the soft ones.

``` r

elevation_masks <- c(
  create_elevation_mask(elevation, preferred, cutoff = "binary"),
  create_elevation_mask(elevation, preferred, cutoff = "linear", tolerance = tolerance),
  create_elevation_mask(elevation, preferred, cutoff = "negative_exponential", tolerance = tolerance)
)
names(elevation_masks) <- c("binary", "linear", "negative_exponential")
```

``` r

terra::plot(
  terra::crop(c(elevation, elevation_masks), range_extent),
  main = c("Elevation (m)", "Binary", "Linear", "Negative exponential"),
  nc = 2, axes = FALSE
)
```

![](general-helper-functions_files/figure-html/elevation-mask-plot-1.png)

## Apply a mask: `apply_elevation_mask()`

[`apply_elevation_mask()`](https://iiasa.github.io/ibis.insights/reference/apply_elevation_mask.md)
multiplies a range or species projection by the mask. It aligns the mask
to the species grid first, and repeats a static mask over every time
step of a temporal projection.

``` r

range_masked <- apply_elevation_mask(elevation_masks[["linear"]], range)
```

``` r

terra::plot(
  terra::crop(c(range, range_masked), range_extent),
  main = c("Range", "Range × linear elevation mask"),
  range = c(0, 1), axes = FALSE
)
```

![](general-helper-functions_files/figure-html/apply-mask-plot-1.png)

[`insights_summary()`](https://iiasa.github.io/ibis.insights/reference/insights_summary.md)
shows how much of the range is left (in km²):

``` r

knitr::kable(rbind(
  "Range" = insights_summary(range, relative = FALSE),
  "Range × elevation mask" = insights_summary(range_masked, relative = FALSE)
), digits = 1)
```

|                        | time | suitability | unit |
|:-----------------------|:-----|------------:|:-----|
| Range                  | NA   |    493206.4 | km2  |
| Range × elevation mask | NA   |    425300.5 | km2  |

Passing the mask as `other` to
[`insights_fraction()`](https://iiasa.github.io/ibis.insights/reference/insights_fraction.md)
has the same effect in a full InSiGHTS run.

## Fine elevation on a coarse grid: `create_elevation_bands()`

Elevation maps are often much finer than the species grid, for example 1
km against 25 km. Averaging the elevation first and masking afterwards
loses the signal: a cell with valleys and peaks gets one middling
elevation and is either fully in or fully out. What we want for each
coarse cell is the *share* of its area that lies within the species’
elevation limits.

For many species, reading the fine map every time is slow.
[`create_elevation_bands()`](https://iiasa.github.io/ibis.insights/reference/create_elevation_bands.md)
reads it once and stores, for every coarse cell, the share of its area
in each elevation band. By default the bands run from -100 to 8,900 m
and are 25 m wide in the lowlands and wider higher up; set `breaks` for
more or less detail.

We use the elevation map of Luxembourg that ships with `terra` (about 1
km) and a grid 25 times coarser:

``` r

dem_fine <- terra::rast(system.file("ex/elev.tif", package = "terra"))
coarse_grid <- terra::aggregate(terra::rast(dem_fine), 25)

bands_file <- tempfile(fileext = ".tif")
create_elevation_bands(dem_fine, coarse_grid, outfile = bands_file)
```

For each species, load the bands and pass them to
[`create_elevation_mask()`](https://iiasa.github.io/ibis.insights/reference/create_elevation_mask.md)
with the species’ limits. It reads only the bands that overlap these
limits and sums their shares. Soft cutoffs work the same way.

``` r

bands <- terra::rast(bands_file)
limits <- c(330, 470)
mask_bands <- create_elevation_mask(bands, limits)
```

We compare it with the exact share, from masking the fine map and
averaging the mask, and with masking the averaged elevation:

``` r

dem_coarse <- terra::resample(dem_fine, coarse_grid, method = "average")
compared <- c(
  terra::resample(create_elevation_mask(dem_fine, limits), coarse_grid, method = "average"),
  mask_bands,
  create_elevation_mask(dem_coarse, limits)
)
names(compared) <- c("exact", "bands", "averaged_elevation")
```

``` r

terra::plot(
  compared,
  main = c("Exact share", "From bands", "Averaged elevation"),
  nc = 3, type = "continuous", range = c(0, 1), axes = FALSE
)
```

![](general-helper-functions_files/figure-html/bands-plot-1.png)

``` r

errors <- abs(compared[[c("bands", "averaged_elevation")]] - compared[["exact"]])
round(terra::global(errors, "mean", na.rm = TRUE), 3)
#>                     mean
#> bands              0.007
#> averaged_elevation 0.297
```

The bands come close to the exact share, while the averaged elevation is
off by about 0.3 per cell. Some points to keep in mind:

- The mask is a share, so do not turn it into 0 and 1 again.
- Set the sea to `NA` before making the bands; sea stored as 0 m counts
  as lowland.
- Multiplying the mask with coarse land use assumes that land use and
  elevation are independent within a cell. If a cell is 60 % forest and
  50 % of it is at a suitable elevation, the product is 30 %, but the
  true overlap can be anywhere between 10 % and 50 %.

## Keep values in bounds: `st_clamp()`

Rescaling or combining layers can push values outside their valid range,
for example below 0 or above 1.
[`st_clamp()`](https://iiasa.github.io/ibis.insights/reference/st_clamp.md)
sets everything below the lower bound to the lower bound and everything
above the upper bound to the upper bound; missing values stay missing.

``` r

raw_suitability <- grassland * 1.4 - 0.2
clamped_suitability <- st_clamp(raw_suitability, lower = 0, upper = 1)
names(raw_suitability) <- "before"
names(clamped_suitability) <- "after"
```

``` r

terra::global(c(raw_suitability, clamped_suitability), "range", na.rm = TRUE)
#>         min     max
#> before -0.2 1.14064
#> after   0.0 1.00000
```

``` r

terra::plot(
  terra::crop(c(raw_suitability, clamped_suitability), range_extent),
  main = c("Before clamping", "Clamped to [0, 1]"),
  axes = FALSE
)
```

![](general-helper-functions_files/figure-html/clamp-plot-1.png)

It works the same way on `stars` objects:

``` r

clamped_stars <- st_clamp(stars::st_as_stars(raw_suitability), lower = 0, upper = 1)
range(clamped_stars[[1]], na.rm = TRUE)
#> [1] 0 1
```

## Match time steps: `align_temporal()`

Climate and land-use projections are often available for different
years.
[`align_temporal()`](https://iiasa.github.io/ibis.insights/reference/align_temporal.md)
takes a `source` series and returns one layer for each time step of a
`target` series. For each target year it uses the most recent source
year at or before it. Target years before the first source year use the
first source layer.

Here land use is available for 2020, 2040 and 2060, and we need it for
2015, 2025, 2045 and 2075.

``` r

source_lu <- c(grassland * 0.5, grassland * 0.8, grassland)
names(source_lu) <- c("grassland_2020", "grassland_2040", "grassland_2060")
terra::time(source_lu) <- as.Date(c("2020-01-01", "2040-01-01", "2060-01-01"))

target <- rep(range, 4)
terra::time(target) <- as.Date(c("2015-01-01", "2025-01-01", "2045-01-01", "2075-01-01"))

aligned_lu <- align_temporal(source_lu, target)
```

Which source layer was used for each target year:

``` r

data.frame(
  target_year = as.integer(terra::time(aligned_lu)),
  source_layer = names(aligned_lu)
)
#>   target_year   source_layer
#> 1        2015 grassland_2020
#> 2        2025 grassland_2020
#> 3        2045 grassland_2040
#> 4        2075 grassland_2060
```

``` r

terra::plot(
  aligned_lu,
  main = paste0(terra::time(aligned_lu), ": uses ", names(aligned_lu)),
  range = c(0, 1), axes = FALSE
)
```

![](general-helper-functions_files/figure-html/align-plot-1.png)

## Predictor ranges from model terms: `create_derivate_range()`

Species distribution models fitted with `ibis.iSDM` can describe a
predictor through *derivative* terms, for example bins such as
`bin_bio01_6_9` (mean annual temperature between 6 and 9 °C). The
internal helper
[`create_derivate_range()`](https://iiasa.github.io/ibis.insights/reference/create_derivate_range.md)
reads the model coefficients and keeps the predictor values that fall
inside terms with a **positive** coefficient. It works for `bin`,
`thresh` and `hinge` terms. Because it is not exported, call it with
`ibis.insights:::`.

Suppose the model split mean annual temperature (`bio01`) into four bins
at the quartiles of European temperature, about -4, 6, 9, 11 and 19 °C.
Only 1 % of our species’ range is colder than 6 °C, half of it lies
between 9 and 11 °C, and none of it is warmer than 15 °C. Plausible
coefficients are then negative for the coldest bin and positive for the
others, strongest for 9–11 °C:

``` r

coefs <- data.frame(
  Feature = c(
    "(Intercept)",
    "bin_bio01_-4_6",
    "bin_bio01_6_9",
    "bin_bio01_9_11",
    "bin_bio01_11_19"
  ),
  Beta = c(0, -1.4, 0.3, 1.1, 0.5)
)
```

The positive bins span 6 to 19 °C, so temperatures in that range are
kept and everything colder becomes 0. With `to_binary = TRUE` the kept
cells are set to 1 instead. A handful of values shows the rule:

``` r

toy <- terra::rast(nrows = 1, ncols = 5, vals = c(-2, 4, 8, 10, 15))
names(toy) <- "bio01"

data.frame(
  bio01 = terra::values(toy)[, 1],
  kept_value = terra::values(ibis.insights:::create_derivate_range(toy, "bio01", coefs))[, 1],
  binary = terra::values(ibis.insights:::create_derivate_range(toy, "bio01", coefs, to_binary = TRUE))[, 1]
)
#>   bio01 kept_value binary
#> 1    -2          0      0
#> 2     4          0      0
#> 3     8          8      1
#> 4    10         10      1
#> 5    15         15      1
```

On the temperature map, the coldest parts of Europe drop out:
Scandinavia, the Alps and the higher Carpathians.

``` r

temperature_mask <- ibis.insights:::create_derivate_range(
  env = temperature,
  varname = "bio01",
  co = coefs,
  to_binary = TRUE
)
```

``` r

terra::plot(
  terra::trim(c(temperature, temperature_mask)),
  main = c("Mean annual temperature (°C)", "Inside positive bins (6–19 °C)"),
  axes = FALSE
)
```

![](general-helper-functions_files/figure-html/derivate-plot-1.png)
