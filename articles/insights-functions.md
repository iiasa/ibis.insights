# 1) General InSiGHTS functions

InSiGHTS estimates how much **suitable habitat** a species has, and how
that amount changes over time. It starts from where the species can live
climatically (a *range* map or species distribution model) and keeps
only the parts that are also covered by suitable *land use*. Optionally,
further masks such as an elevation preference can be applied. For every
grid cell:

``` math
\text{habitat} = \text{range} \times \min\Big(1, \sum_k \text{land use}_k\Big) \times \text{other masks}
```

The result can then be summed into a total area and, for time series,
turned into an index of change relative to the first time step.

This article walks through the four main functions with the small
rasters that ship with the package, so every example runs offline.

| Function | Use it when | Returns |
|----|----|----|
| [`insights_fraction()`](https://iiasa.github.io/ibis.insights/reference/insights_fraction.md) | Land-use layers are **fractions** of each cell (values in `[0, 1]`). | Suitable habitat as a fraction of each cell. |
| [`insights_area()`](https://iiasa.github.io/ibis.insights/reference/insights_area.md) | Land-use layers are already **areas** per cell (e.g. km²). | Suitable habitat in area units. |
| [`insights_discount()`](https://iiasa.github.io/ibis.insights/reference/insights_discount.md) | Newly established habitat should count less than mature habitat. | The land-use layer, down-weighted by habitat age. |
| [`insights_summary()`](https://iiasa.github.io/ibis.insights/reference/insights_summary.md) | You want totals or a change index from the refined rasters. | A table with one row per time step. |

``` r

library(ibis.insights)
library(terra)
library(stars)

# Print result tables rounded to 3 decimals.
show_table <- function(x) knitr::kable(x, digits = 3)
```

## Example inputs

Three kinds of input are used throughout:

- **Range** (`example_range.tif`): a binary map, 1 where the species can
  occur and 0 elsewhere.
- **Land use** (`Grassland.tif`, `Sparsely.vegetated.areas.tif`): the
  share of each 10 × 10 km cell covered by each class. The files store
  shares as integers from 0 to 10,000, so we divide by 10,000 to get
  fractions. Both classes are treated as suitable habitat for this
  example species.
- **Other mask** (`DEM.tif`): already a 0/1 layer, where 1 marks
  suitable elevation. Any extra mask must be scaled to `[0, 1]` like
  this.

``` r

extdata <- function(file) {
  system.file("extdata", file, package = "ibis.insights", mustWork = TRUE)
}

range <- terra::rast(extdata("example_range.tif"))

lu_fraction <- c(
  terra::rast(extdata("Grassland.tif")),
  terra::rast(extdata("Sparsely.vegetated.areas.tif"))
) / 10000
names(lu_fraction) <- c("grassland", "sparse_vegetation")

elevation_mask <- terra::rast(extdata("DEM.tif"))
names(elevation_mask) <- "elevation_mask"
```

All four maps share the same colour scale from 0 to 1.

``` r

terra::plot(
  c(range, lu_fraction, elevation_mask),
  main = c("Range", "Grassland share", "Sparse vegetation share", "Elevation mask"),
  range = c(0, 1), axes = FALSE
)
```

![](insights-functions_files/figure-html/plot-inputs-1.png)

## Fractional land use: `insights_fraction()`

[`insights_fraction()`](https://iiasa.github.io/ibis.insights/reference/insights_fraction.md)
applies the equation above. The land-use classes are summed per cell;
`clamp = TRUE` caps that sum at 1 so that overlapping classes cannot
make a cell more than 100 % suitable. The elevation mask is passed with
`other`.

``` r

aoh_fraction <- insights_fraction(
  range = range,
  lu = lu_fraction,
  other = elevation_mask,
  clamp = TRUE
)
```

Each cell now holds the fraction of that cell that is suitable habitat.
Outside the range every cell is 0, so from here on the maps zoom in on
the range.

``` r

# Bounding box of the cells where range == 1.
range_extent <- terra::ext(terra::trim(terra::subst(range, 0, NA)))

terra::plot(
  terra::crop(aoh_fraction, range_extent),
  main = "Suitable habitat (fraction of each cell)",
  axes = FALSE
)
```

![](insights-functions_files/figure-html/fraction-plot-1.png)

[`insights_summary()`](https://iiasa.github.io/ibis.insights/reference/insights_summary.md)
multiplies each fraction by the cell area and adds them up. With a
single map and `relative = FALSE` it returns one total, in km².

``` r

show_table(insights_summary(aoh_fraction, relative = FALSE))
```

| time | suitability | unit |
|:-----|------------:|:-----|
| NA   |    23590.72 | km2  |

## Land use as area: `insights_area()`

If your land-use layers are already areas (for example km² of grassland
per cell), use
[`insights_area()`](https://iiasa.github.io/ibis.insights/reference/insights_area.md)
instead. Here we convert the fractions to km² with
[`terra::cellSize()`](https://rspatial.github.io/terra/reference/cellSize.html)
to show that both routes give the same answer.

``` r

cell_area_km2 <- terra::cellSize(lu_fraction[[1]], unit = "km")
lu_area_km2 <- lu_fraction * cell_area_km2

aoh_area <- insights_area(
  range = range,
  lu = lu_area_km2,
  other = elevation_mask
)
```

``` r

terra::plot(
  terra::crop(aoh_area, range_extent),
  main = "Suitable habitat (km² per cell)",
  axes = FALSE
)
```

![](insights-functions_files/figure-html/area-plot-1.png)

The output is already in km², so tell
[`insights_summary()`](https://iiasa.github.io/ibis.insights/reference/insights_summary.md)
not to multiply by cell area again with `toArea = FALSE`. The `unit`
column then reads `input`, meaning “the units of the input”, here km².

``` r

show_table(insights_summary(aoh_area, toArea = FALSE, relative = FALSE))
```

| time | suitability | unit  |
|:-----|------------:|:------|
| NA   |    23590.72 | input |

The total matches the fractional result above.

## Habitat maturity: `insights_discount()`

Newly created habitat, such as a young forest, does not offer the same
value as mature habitat.
[`insights_discount()`](https://iiasa.github.io/ibis.insights/reference/insights_discount.md)
multiplies a land-use layer by a **maturity factor** between 0 and 1
that grows with habitat age. Run it on the land-use layer *before*
[`insights_fraction()`](https://iiasa.github.io/ibis.insights/reference/insights_fraction.md)
or
[`insights_area()`](https://iiasa.github.io/ibis.insights/reference/insights_area.md).

Three ways to describe the maturity curve are supported. Choose the one
that matches the information you have:

| Arguments | Meaning |
|----|----|
| `target_age`, `target` (default) | Habitat reaches `target` (e.g. 95 %) of its full value at `target_age`. |
| `tau` | Time scale of an exponential approach: about 63 % of full value at age `tau`. |
| `a50`, `k` | S-shaped curve: 50 % of full value at age `a50`; `k` sets how steep the step is. |

To see the curves, we apply each form to a land-use value of 1 at ages
from 0 to 60 years, so the output equals the maturity factor itself.

``` r

ages <- 0:60
age_layer <- terra::rast(nrows = 1, ncols = length(ages), vals = ages)
full_habitat <- terra::rast(age_layer, vals = 1)

maturity <- cbind(
  target_age = terra::values(insights_discount(full_habitat, age_layer, target_age = 20, target = 0.95)),
  tau = terra::values(insights_discount(full_habitat, age_layer, tau = 10)),
  a50_k = terra::values(insights_discount(full_habitat, age_layer, a50 = 10, k = 0.4))
)

curve_cols <- c("#1F6E8C", "#E07A1F", "#5B8E3E")
matplot(
  ages, maturity,
  type = "l", lty = 1, lwd = 2, col = curve_cols,
  xlab = "Habitat age (years)", ylab = "Maturity factor",
  main = "How habitat value grows with age"
)
abline(h = 0.95, v = 20, lty = 3, col = "grey50")
legend(
  "bottomright",
  legend = c("target_age = 20, target = 0.95", "tau = 10", "a50 = 10, k = 0.4"),
  col = curve_cols, lwd = 2, bty = "n"
)
```

![](insights-functions_files/figure-html/discount-curves-1.png)

In a real analysis the age layer comes from land-use history, for
example the years since a cell became grassland. The example data has no
such layer, so we invent one: cells with more grassland are assumed to
be older (up to 40 years). `age` and `target_age` must use the same time
unit.

``` r

grassland_age <- lu_fraction[["grassland"]] * 40
names(grassland_age) <- "grassland_age_years"

grassland_discounted <- insights_discount(
  lu = lu_fraction[["grassland"]],
  age = grassland_age,
  target_age = 20,
  target = 0.95
)
```

``` r

terra::plot(
  terra::crop(c(lu_fraction[["grassland"]], grassland_age, grassland_discounted), range_extent),
  main = c("Grassland share", "Assumed age (years)", "Discounted grassland"),
  nc = 3, axes = FALSE
)
```

![](insights-functions_files/figure-html/discount-plot-1.png)

The discounted grassland then replaces the original layer in the usual
InSiGHTS call.

``` r

lu_discounted <- c(grassland_discounted, lu_fraction[["sparse_vegetation"]])

aoh_discounted <- insights_fraction(
  range = range,
  lu = lu_discounted,
  other = elevation_mask,
  clamp = TRUE
)
```

Both maps use the same colour scale, so darker cells in the right panel
are habitat lost to the discount.

``` r

max_value <- terra::global(aoh_fraction, "max", na.rm = TRUE)[[1]]
terra::plot(
  terra::crop(c(aoh_fraction, aoh_discounted), range_extent),
  main = c("Without discount", "With grassland discount"),
  range = c(0, max_value), axes = FALSE
)
```

![](insights-functions_files/figure-html/discounted-aoh-plot-1.png)

Counting young grassland at reduced value lowers the total habitat area:

``` r

show_table(rbind(
  "Without discount" = insights_summary(aoh_fraction, relative = FALSE),
  "With grassland discount" = insights_summary(aoh_discounted, relative = FALSE)
))
```

|                         | time | suitability | unit |
|:------------------------|:-----|------------:|:-----|
| Without discount        | NA   |    23590.72 | km2  |
| With grassland discount | NA   |    11646.50 | km2  |

## Indicators over time: `insights_summary()`

With several time steps,
[`insights_summary()`](https://iiasa.github.io/ibis.insights/reference/insights_summary.md)
also reports how habitat changed relative to the first step. To make the
numbers easy to check, we build a toy series in which habitat shrinks by
20 % and then by 40 % of its 2020 value. Time stamps are set with
[`terra::time()`](https://rspatial.github.io/terra/reference/time.html).

``` r

aoh_series <- c(aoh_fraction, aoh_fraction * 0.8, aoh_fraction * 0.6)
terra::time(aoh_series, tstep = "years") <- c(2020, 2040, 2060)
```

With `relative = FALSE` you get the total habitat area for each year:

``` r

show_table(insights_summary(aoh_series, relative = FALSE))
```

| time | suitability | unit |
|-----:|------------:|:-----|
| 2020 |    23590.72 | km2  |
| 2040 |    18872.57 | km2  |
| 2060 |    14154.43 | km2  |

With `relative = TRUE` (the default) the table describes change from the
first year instead. Note that `suitability` then holds the
**difference** in km² from 2020, not the total.

``` r

show_table(insights_summary(aoh_series, relative = TRUE, symmetric = TRUE))
```

| time | suitability | unit | relative_change | relative_change_sym |
|-----:|------------:|:-----|----------------:|--------------------:|
| 2020 |       0.000 | km2  |             0.0 |               0.000 |
| 2040 |   -4718.143 | km2  |            -0.2 |              -0.111 |
| 2060 |   -9436.287 | km2  |            -0.4 |              -0.250 |

The two index columns are fractions, so `-0.2` means a 20 % loss:

- `relative_change` is $`(x_t - x_0) / x_0`$: the familiar percentage
  change, here exactly `-0.2` and `-0.4`.
- `relative_change_sym` (added with `symmetric = TRUE`) is
  $`(x_t - x_0) / (x_t + x_0)`$. It always stays between -1 and 1, and
  treats gains and losses alike: halving habitat (100 → 50) gives -0.33,
  and doubling it back (50 → 100) gives +0.33. The ordinary relative
  change gives -0.5 and +1 for the same two steps. Prefer it when
  baseline areas are small or when comparing many species.

The same calculations are available for any numeric vector as
[`relChange()`](https://iiasa.github.io/ibis.insights/reference/relChange.md)
and
[`relChangeSym()`](https://iiasa.github.io/ibis.insights/reference/relChangeSym.md).

## A real time series: *Bombina bombina*

The package also ships a projected range of the fire-bellied toad
(*Bombina bombina*) under the SSP1-2.6 climate scenario, from 2015 to
2095 in 10-year steps. It is a `stars` object; we use its
`ensemble_threshold` attribute, a binary range map for each time step.

``` r

bombina_range <- stars::read_mdim(extdata("Bombina_bombina__ssp126.nc"))
#> for reading time stamps, package CFtime is required: please install it first
bombina_range <- split(bombina_range)["ensemble_threshold"]
bombina_range
#> stars object with 3 dimensions and 1 attribute
#> attribute(s):
#>                     Min. 1st Qu. Median      Mean 3rd Qu. Max.   NAs
#> ensemble_threshold     0       0      0 0.1154097       0    1 90990
#> dimension(s):
#>      from  to offset delta         refsys
#> x       1 145  -31.5   0.5 WGS 84 (CRS84)
#> y       1  96     75  -0.5 WGS 84 (CRS84)
#> time    1   9     NA    NA        udunits
#>                                                                               values
#> x                                                                               NULL
#> y                                                                               NULL
#> time [16436,20089) [days since 1970-01-01],...,[45656,49308) [days since 1970-01-01]
#>      x/y
#> x    [x]
#> y    [y]
#> time
```

We combine it with today’s land use, held constant over time, so any
change in habitat comes from the shifting climatic range alone. The
range is on a 0.5° longitude/latitude grid while the land-use maps are
on a 10 km projected grid.
[`insights_fraction()`](https://iiasa.github.io/ibis.insights/reference/insights_fraction.md)
reprojects and resamples the land use to the range grid automatically,
and says so in a message.

``` r

bombina_aoh <- insights_fraction(
  range = bombina_range,
  lu = lu_fraction,
  clamp = TRUE
)
#> Reprojecting land-use layer(s) to the target CRS.
#> Resampling land-use layer(s) to the target grid.

bombina_summary <- insights_summary(bombina_aoh, relative = TRUE, symmetric = TRUE)
show_table(bombina_summary)
```

| time | suitability | unit | relative_change | relative_change_sym |
|-----:|------------:|:-----|----------------:|--------------------:|
| 2015 |       0.000 | km2  |           0.000 |               0.000 |
| 2025 |   -1760.229 | km2  |          -0.021 |              -0.010 |
| 2035 |   -9637.467 | km2  |          -0.114 |              -0.060 |
| 2045 |   -7887.350 | km2  |          -0.093 |              -0.049 |
| 2055 |   -9587.168 | km2  |          -0.113 |              -0.060 |
| 2065 |  -13247.307 | km2  |          -0.156 |              -0.085 |
| 2075 |  -12746.687 | km2  |          -0.150 |              -0.081 |
| 2085 |  -15312.780 | km2  |          -0.180 |              -0.099 |
| 2095 |  -16806.513 | km2  |          -0.198 |              -0.110 |

Maps of four of the nine time steps, zoomed in on central and eastern
Europe (0–41° E, 40–60° N) and drawn on a shared colour scale:

``` r

bombina_maps <- terra::crop(terra::rast(bombina_aoh), terra::ext(0, 41, 40, 60))
bombina_dates <- as.Date(stars::st_get_dimension_values(bombina_aoh, "time"))
bombina_years <- lubridate::year(bombina_dates)
max_value <- max(terra::global(bombina_maps, "max", na.rm = TRUE))

shown <- c(1, 4, 7, 9)
terra::plot(
  bombina_maps[[shown]],
  main = bombina_years[shown],
  range = c(0, max_value),
  nc = 2, axes = FALSE
)
```

![](insights-functions_files/figure-html/temporal-plot-1.png)

The index shows a gradual loss of habitat. Both measures agree on the
direction; the symmetric version is smaller in magnitude for losses, as
explained above.

``` r

index_cols <- c("#1F6E8C", "#E07A1F")
matplot(
  as.integer(bombina_years),
  bombina_summary[, c("relative_change", "relative_change_sym")] * 100,
  type = "b", pch = 19, lty = 1, col = index_cols,
  xlab = "Year", ylab = "Change in habitat since 2015 (%)",
  main = "Bombina bombina habitat under SSP1-2.6"
)
abline(h = 0, lty = 2, col = "grey50")
legend(
  "bottomleft",
  legend = c("Relative change", "Symmetric relative change"),
  col = index_cols, pch = 19, bty = "n"
)
```

![](insights-functions_files/figure-html/temporal-index-plot-1.png)

To write results to disk instead of returning them, pass a file name
with `outfile`. `SpatRaster` results are written as GeoTIFF and `stars`
results as NetCDF, which keeps the time axis (this needs the **ncdf4**
package).
