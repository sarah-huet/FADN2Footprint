# Estimate Biodiversity Value Index (BVI) for Crops

Calculates the Biodiversity Value Index (BVI) per hectare and per tonne
for crop outputs within a `FADN2Footprint` object.

This function assesses biodiversity performance by:

1.  Calculating raw metric scores based on non-linear response
    functions.

2.  Rescaling scores to a `[0, 1]` range.

3.  Aggregating scores using weighted mean.

4.  Normalizing based on land use type (Arable vs Grassland) following
    Gallego-Zamorano et al. (2022) and Lindner et al. (2019).

5.  Converting the result into a per-tonne impact using yield data.

## Usage

``` r
f_BVIAS_crops(
  object,
  overwrite = FALSE,
  BVIAS_constants = NULL,
  BVIAS_weights = NULL
)
```

## Arguments

- object:

  An object of class `FADN2Footprint`.

- overwrite:

  Logical (default FALSE). If FALSE and cached results exist, the
  function returns the cached object and no recomputation is performed.
  If TRUE, existing cached GHGE results are ignored and computations are
  re-run.

- BVIAS_constants:

  A data.frame containing the model constants (\$\$\alpha, \beta,
  \gamma, \delta, \epsilon, \sigma\$\$) for the non-linear response
  functions. If `NULL`, uses the default package data
  (`data_extra$BVIAS_var_constant`).

- BVIAS_weights:

  A data.frame containing the weights for each metric. If `NULL`, uses
  the default package data (`data_extra$BVIAS_var_weight`).

## Value

A list containing two data frames:

- `y`:

  Intermediate data frame with raw and rescaled metric scores per
  observation and metric code.

- `BVIAS`:

  The aggregated results per farm/crop/year. Key columns include:

  - `BV_LU`: Weighted mean of metric scores.

  - `BV_norm`: Normalized biodiversity value based on land use type
    ranges.

  - `BVI_ha`: Biodiversity Value Index per hectare (inverse of local
    quality).

  - `BVI_t`: Biodiversity Value Index per tonne of crop produced.

## Details

**Caching:** If `object@footprints$BVIAS$BVI_crop` is already populated,
the function returns the cached value immediately.

**Methodology:** The raw score \\y\\ for each metric is calculated using
the following response function: \$\$y = \gamma + \epsilon \cdot
\exp\left(-\frac{\|(x\_{norm}^\delta -
\beta)^\alpha\|}{2\sigma^\alpha}\right)\$\$

These raw scores are then rescaled to `[0, 1]` based on the minimum and
maximum values observed per metric and land use type.

The final `BV_norm` is calculated by interpolating the weighted mean of
\\y\\ (`BV_LU`) between reference values for "grassland" (min: 0.44,
max: 0.92) and "arable" (min: 0.23, max: 0.52) following
Gallego-Zamorano et al. (2022) and Lindner et al. (2019).

Finally:

- \\BVI\_{ha} = 1 - BV\_{norm}\\ (Assuming \\BV\_{loc} \approx
  BV\_{norm}\\)

- \\BVI\_{t} = BVI\_{ha} / yield\\

## References

Lindner, J.P., Fehrenbach, H., Winter, L., Bloemer, J., Knuepffer, E.,
2019. Valuing Biodiversity in Life Cycle Impact Assessment.
Sustainability 11, 5628.
[doi:10.3390/su11205628](https://doi.org/10.3390/su11205628)
Gallego-Zamorano, J., Huijbregts, M.A.J., Schipper, A.M., 2022. Changes
in plant species richness due to land use and nitrogen deposition across
the globe. Diversity and Distributions 28, 745–755.
[doi:10.1111/ddi.13476](https://doi.org/10.1111/ddi.13476)
