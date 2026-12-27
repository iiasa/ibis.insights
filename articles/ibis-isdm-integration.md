# 2) ibis.iSDM integration

`ibis.insights` works directly with species distribution models fitted
in [`ibis.iSDM`](https://iiasa.github.io/ibis.iSDM/). In this article we
fit a small model, project it into the future, and turn both the current
prediction and the projection into habitat estimates with InSiGHTS.

What can be passed straight to
[`insights_fraction()`](https://iiasa.github.io/ibis.insights/reference/insights_fraction.md)
and
[`insights_area()`](https://iiasa.github.io/ibis.insights/reference/insights_area.md):

| ibis.iSDM object | What InSiGHTS uses | Requirement |
|----|----|----|
| `DistributionModel` (from [`train()`](https://iiasa.github.io/ibis.iSDM/reference/train.html)) | The thresholded current prediction. | Call [`threshold()`](https://iiasa.github.io/ibis.iSDM/reference/threshold.html) on the model first. |
| `BiodiversityScenario` (from [`project()`](https://rspatial.github.io/terra/reference/project.html)) | The thresholded projection, one layer per time step. | Add [`threshold()`](https://iiasa.github.io/ibis.iSDM/reference/threshold.html) **before** [`project()`](https://rspatial.github.io/terra/reference/project.html). |

Everything else is ordinary raster work: extract the layers you need
from the ibis object and pass them on as `SpatRaster` or `stars`
objects. Two common cases are shown below: discounting land use by
habitat age, and using continuous suitability instead of a binary
threshold.

``` r

library(ibis.insights)
library(ibis.iSDM)
library(terra)
library(stars)
library(sf)

# Print result tables rounded to 3 decimals.
show_table <- function(x) knitr::kable(x, digits = 3)
```

## Example data

All data come with `ibis.iSDM`:

- a 50 km background grid of Europe, which defines where the model
  predicts;
- observations of a virtual species, recorded as present or absent;
- a cube of climate and land-use predictors with yearly values from 2015
  to
  2100. We keep every tenth year (2015, 2025, …, 2095) to keep the
        example fast. The 2015 slice is used to fit the model.

``` r

ibis_file <- function(file) {
  system.file("extdata", file, package = "ibis.iSDM", mustWork = TRUE)
}

background <- terra::rast(ibis_file("europegrid_50km.tif"))

virtual_points <- sf::st_read(ibis_file("input_data.gpkg"), "points", quiet = TRUE)

predictor_files <- list.files(ibis_file("predictors_presfuture"), full.names = TRUE)
suppressWarnings(
  pred_future <- stars::read_stars(predictor_files)[, , , seq(1, 86, by = 10)]
)
sf::st_crs(pred_future) <- sf::st_crs(4326)

# Current (2015) predictors as a SpatRaster, using an ibis.iSDM helper.
pred_current <- ibis.iSDM:::stars_to_raster(pred_future, 1)[[1]]
names(pred_current) <- names(pred_future)
```

InSiGHTS also needs land use. We take two of the predictors, cropland
(`crops`) and secondary forest (`secdf`), rescale them to `[0, 1]` and
treat them as the habitat classes of our virtual species.

``` r

land_use_current <- ibis.iSDM::predictor_transform(
  pred_current[[c("crops", "secdf")]],
  option = "norm"
) |>
  round(2)
names(land_use_current) <- c("crops", "secondary_forest")
```

``` r

terra::plot(
  c(background, land_use_current),
  main = c("Model background", "Cropland share", "Secondary forest share"),
  nc = 3, axes = FALSE
)
```

![](ibis-isdm-integration_files/figure-html/input-plots-1.png)

## Fit and threshold a model

We add pseudo-absences, fit a simple GLM, and convert the predicted
suitability into a binary range map with a percentile threshold.

``` r

set.seed(42) # pseudo-absences are random; fix them so the numbers are reproducible
poa <- virtual_points |>
  add_pseudoabsence(field_occurrence = "Observed", template = background)

distribution_model <- distribution(background) |>
  add_biodiversity_poipa(
    poa,
    field_occurrence = "Observed",
    name = "Virtual points"
  ) |>
  add_predictors(pred_current, transform = "none", derivates = "none") |>
  engine_glm()

modf <- train(
  distribution_model,
  runname = "Null",
  only_linear = FALSE,
  filter_predictors = "none",
  inference_only = FALSE,
  verbose = FALSE
)
modf <- threshold(modf, method = "perc", value = 0.3)
```

The model now holds two maps: the continuous `prediction` and the binary
`threshold_percentile`. InSiGHTS uses the latter.

``` r

modf$show_rasters()
#> [1] "prediction"           "threshold_percentile"
```

``` r

modf$plot_threshold()
```

![](ibis-isdm-integration_files/figure-html/threshold-plot-1.png)

## Habitat from a fitted model

Pass the model as `range`. InSiGHTS takes its thresholded map, sums the
two land-use classes in each cell and multiplies the two.

``` r

threshold_aoh <- insights_fraction(
  range = modf,
  lu = land_use_current,
  clamp = TRUE
)

show_table(insights_summary(threshold_aoh, relative = FALSE))
```

| time | suitability | unit |
|:-----|------------:|:-----|
| NA   |    846822.1 | km2  |

The three maps below show each step: the binary range from the model,
the combined land-use share, and the resulting habitat.

``` r

threshold_layer <- modf$get_data("threshold_percentile")
summed_land_use <- st_clamp(sum(land_use_current), lb = 0, ub = 1)

terra::plot(
  c(threshold_layer, summed_land_use, threshold_aoh),
  main = c("Model range (threshold)", "Habitat land use", "Suitable habitat"),
  range = c(0, 1), nc = 3, axes = FALSE
)
```

![](ibis-isdm-integration_files/figure-html/distribution-fraction-plot-1.png)

If your land use is in area units, use
[`insights_area()`](https://iiasa.github.io/ibis.insights/reference/insights_area.md)
in the same way. With km² of land use per cell the total matches the
fractional result above.

``` r

land_use_area <- land_use_current * terra::cellSize(land_use_current[[1]], unit = "km")

threshold_area <- insights_area(range = modf, lu = land_use_area)

show_table(insights_summary(threshold_area, toArea = FALSE, relative = FALSE))
```

| time | suitability | unit  |
|:-----|------------:|:------|
| NA   |    846822.1 | input |

## Prepare land use first: habitat maturity

Steps such as
[`insights_discount()`](https://iiasa.github.io/ibis.insights/reference/insights_discount.md)
work on the land-use rasters, not on the ibis object. Apply them first,
then pass the prepared layers together with the model. The example data
has no forest age, so we assume, purely for illustration, that cells
with more secondary forest have older forest (up to 40 years).

``` r

forest_age <- land_use_current[["secondary_forest"]] * 40

discounted_forest <- insights_discount(
  lu = land_use_current[["secondary_forest"]],
  age = forest_age,
  target_age = 20,
  target = 0.95
)

discounted_land_use <- c(land_use_current[["crops"]], discounted_forest)

discounted_aoh <- insights_fraction(
  range = modf,
  lu = discounted_land_use,
  clamp = TRUE
)
```

``` r

terra::plot(
  c(land_use_current[["secondary_forest"]], forest_age, discounted_forest),
  main = c("Secondary forest share", "Assumed age (years)", "Discounted forest"),
  nc = 3, axes = FALSE
)
```

![](ibis-isdm-integration_files/figure-html/distribution-discount-plot-1.png)

Counting young forest at reduced value lowers the habitat total
slightly:

``` r

show_table(rbind(
  "Without discount" = insights_summary(threshold_aoh, relative = FALSE),
  "With forest discount" = insights_summary(discounted_aoh, relative = FALSE)
))
```

|                      | time | suitability | unit |
|:---------------------|:-----|------------:|:-----|
| Without discount     | NA   |    846822.1 | km2  |
| With forest discount | NA   |    815485.5 | km2  |

## Habitat in future scenarios

To project the model, build a
[`scenario()`](https://iiasa.github.io/ibis.iSDM/reference/scenario.html)
with the future predictors. Calling
[`threshold()`](https://iiasa.github.io/ibis.iSDM/reference/threshold.html)
before
[`project()`](https://rspatial.github.io/terra/reference/project.html)
stores a thresholded map for every time step, which is what InSiGHTS
needs.

``` r

mod <- scenario(modf, reuse_limits = FALSE, copy_model = TRUE) |>
  add_predictors(env = pred_future, transform = "none", derivates = "none") |>
  threshold() |>
  project()

names(mod$get_data())
#> [1] "suitability" "threshold"
```

Land-use projections are often available for fewer years than the
climate projection. Here we only give land use for 2015 and 2095.
InSiGHTS matches them to the scenario with
[`align_temporal()`](https://iiasa.github.io/ibis.insights/reference/align_temporal.md):
each scenario year uses the most recent land-use year at or before it,
so 2015 to 2085 use the 2015 land use and 2095 uses the 2095 land use.

``` r

land_use_future <- pred_future[c("crops", "secdf")][, , , c(1, 9)]
land_use_future <- ibis.iSDM::predictor_transform(land_use_future, option = "norm") |>
  round(2)
names(land_use_future) <- c("crops", "secondary_forest")

stars::st_get_dimension_values(land_use_future, "time")
#> Units: [days since 1970-1-1]
#> [1] 16436 45656
```

``` r

scenario_aoh <- insights_fraction(
  range = mod,
  lu = land_use_future,
  clamp = TRUE
)

scenario_summary <- insights_summary(scenario_aoh, relative = TRUE, symmetric = TRUE)
show_table(scenario_summary)
```

| time       | suitability | unit | relative_change | relative_change_sym |
|:-----------|------------:|:-----|----------------:|--------------------:|
| 2015-01-01 |        0.00 | km2  |           0.000 |               0.000 |
| 2025-01-01 |   -49272.71 | km2  |          -0.058 |              -0.030 |
| 2035-01-01 |  -120852.81 | km2  |          -0.143 |              -0.077 |
| 2045-01-01 |  -177159.05 | km2  |          -0.209 |              -0.117 |
| 2055-01-01 |  -251152.99 | km2  |          -0.297 |              -0.174 |
| 2065-01-01 |  -344887.04 | km2  |          -0.407 |              -0.256 |
| 2075-01-01 |  -442195.13 | km2  |          -0.522 |              -0.353 |
| 2085-01-01 |  -522194.84 | km2  |          -0.617 |              -0.446 |
| 2095-01-01 |  -602957.75 | km2  |          -0.712 |              -0.553 |

`suitability` is the change in km² since 2015; `relative_change` and
`relative_change_sym` are the same change as a fraction (see article 1
for the difference between the two).

``` r

scenario_maps <- terra::rast(scenario_aoh)
scenario_years <- lubridate::year(stars::st_get_dimension_values(scenario_aoh, "time"))

shown <- c(1, 5, 9)
terra::plot(
  scenario_maps[[shown]],
  main = scenario_years[shown],
  range = c(0, 1), nc = 3, axes = FALSE
)
```

![](ibis-isdm-integration_files/figure-html/scenario-plots-1.png)

## Binary threshold or continuous suitability?

The direct methods always use the **thresholded** map, where every cell
is either in or out of the range. To keep the model’s continuous
suitability (0 to 1) instead, take that layer from the scenario and pass
it as an ordinary `stars` object.

``` r

suitability_projection <- mod$get_data()["suitability"]

suitability_aoh <- insights_fraction(
  range = suitability_projection,
  lu = land_use_future,
  clamp = TRUE
)

suitability_summary <- insights_summary(suitability_aoh, relative = TRUE)
```

The two approaches can tell quite different stories. With a threshold, a
cell drops out completely once its suitability falls below the cut-off;
with continuous suitability, the same cell loses value gradually.

``` r

years <- as.integer(scenario_years)
index_cols <- c("#1F6E8C", "#E07A1F")
matplot(
  years,
  cbind(scenario_summary$relative_change, suitability_summary$relative_change) * 100,
  type = "b", pch = 19, lty = 1, col = index_cols,
  xlab = "Year", ylab = "Change in habitat since 2015 (%)",
  main = "Threshold vs. continuous suitability"
)
abline(h = 0, lty = 2, col = "grey50")
legend(
  "bottomleft",
  legend = c("Thresholded range (direct method)", "Continuous suitability"),
  col = index_cols, pch = 19, bty = "n"
)
```

![](ibis-isdm-integration_files/figure-html/compare-plot-1.png)

Use the thresholded workflow when you need area of habitat in the
classic sense (a species is present or not), and continuous suitability
when the strength of the climatic signal should carry through to the
final index.
