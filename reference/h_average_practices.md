# Helpers for FADN2Footprint package: Impute Average Practices using Hierarchical Fallback

Calculates weighted averages of crop practices at a primary grouping
level (e.g., NUTS2 & Organic). If data is missing (NA) or insufficient
at that level, it imputes values from a secondary, coarser grouping
level (e.g., Country & Organic).

## Usage

``` r
h_average_practices(
  data,
  target_vars,
  primary_grp,
  secondary_grp,
  weight_var = NULL,
  min_obs = 15
)
```

## Arguments

- data:

  A data.frame or tibble containing the FADN/Practice data.

- target_vars:

  A character vector of column names to calculate averages for (e.g.,
  c("fertilizer_n", "yield")).

- primary_grp:

  A character vector of column names for the fine-scale grouping (e.g.,
  c("NUTS2", "ORGANIC")).

- secondary_grp:

  A character vector of column names for the coarse-scale grouping
  (e.g., c("COUNTRY", "ORGANIC")).

- weight_var:

  (Optional) Character string of the weighting variable (e.g., "SYS02").
  If NULL, simple mean is used.

- min_obs:

  (Optional) Minimum number of valid (non-NA) observations required
  within a primary group for the average to be computed. If the count is
  not strictly greater than `min_obs`, the primary average is set to
  `NA` (and later imputed from the secondary level, if available).
  Default is 15.

## Value

A [`tibble`](https://tibble.tidyverse.org/reference/tibble.html)
containing the primary grouping columns and the imputed average
practices. The tibble includes columns for each of the `target_vars` and
the grouping columns specified in `primary_grp`.

## Details

At the primary level, an average is only computed if the number of valid
(non-NA) observations exceeds `min_obs`; otherwise it is set to `NA`
and, if possible, replaced by the corresponding secondary-level
(fallback) average, which is not subject to this minimum observation
filter.
