# Generate a mock FADN panel (farms followed over several years)

Extends
[`h_generate_mock_data()`](https://sarah-huet.github.io/FADN2Footprint/reference/h_generate_mock_data.md)
with (1) dependence between variables and (2) a rotating panel
reproducing national FADN sampling plans, in which most farms stay in
the sample from one year to the next.

## Usage

``` r
h_generate_mock_panel(
  n,
  years,
  continuous_stats = NULL,
  categorical_stats = NULL,
  group_cols = NULL,
  group_weights = NULL,
  dependence = NULL,
  dependence_by = NULL,
  cat_lookup = NULL,
  id_prefix = "FARM_",
  id_col = "ID",
  year_col = "YEAR",
  seed = 42
)
```

## Arguments

- n:

  Number of farms per year (all groups together).

- years:

  Integer vector of simulated years.

- continuous_stats, categorical_stats, group_cols, group_weights:

  As in
  [`h_generate_mock_data()`](https://sarah-huet.github.io/FADN2Footprint/reference/h_generate_mock_data.md).

- dependence:

  Either one dependence list applied to every group, or a named list of
  such lists, named by the values of `dependence_by`. A dependence list
  may contain (all optional, all dimensionless):

  retention

  :   Probability (0-1) that a farm in the sample in year t is still in
      it in year t+1. Default 0 (independent cross-sections).

  cor_core

  :   Correlation matrix (with dimnames) of the latent normal scores of
      core continuous variables.

  size_loading

  :   Correlation of non-core variables with the size score (scalar, or
      named vector with optional `.default`).

  family_cor

  :   Latent correlation shared by non-core variables of the same family
      (scalar in \[0, 1)).

  family

  :   Optional family of each variable (named character vector, or one
      string putting all variables in the same family).

  autocorr

  :   Year-to-year correlation of latent scores (scalar or named
      vector).

  size_autocorr

  :   Year-to-year correlation of the size score.

  cat_persistence

  :   Probability (0-1) of keeping the previous level of a categorical
      variable (scalar or named vector).

  ordinal_loading

  :   Named vector: categorical variables with numeric ordered levels
      (e.g. economic size class `SIZC`) driven by the size score, with
      this latent correlation.

- dependence_by:

  Name of the column of `group_cols` used to pick the dependence list
  (e.g. `"COUNTRY"`), or `NULL`.

- cat_lookup:

  Optional data.frame with columns `from_var`, `from_level`, `to_var`,
  `to_level` describing nested classifications, applied in row order.

- id_prefix:

  Prefix of generated farm identifiers.

- id_col, year_col:

  Names of the identifier and year columns.

- seed:

  Random seed.

## Value

A data.frame with one row per farm and year (variables in the units of
the descriptive statistics), plus `id_col` and `year_col`. Attribute
`"latent"`: data.frame (`id_col`, `year_col`, `.size`) giving the latent
standard-normal size score of each farm-year, used by
[`h_generate_mock_child_panel()`](https://sarah-huet.github.io/FADN2Footprint/reference/h_generate_mock_child_panel.md).

## Details

Marginal distributions are those of
[`h_generate_mock_data()`](https://sarah-huet.github.io/FADN2Footprint/reference/h_generate_mock_data.md)
(same descriptive statistics, same per-group/per-year mean matching).
Values are obtained by inverse-CDF transformation of latent normal
scores built by `.h_mock_latent()` (Gaussian copula on core variables,
latent farm-size score and product-family factors for the others).

Panel dynamics, for each group and year after the first: each farm stays
in the sample with probability `retention`; leaving farms are replaced
by new farms so that the group size stays constant. Latent scores of
staying farms follow a stationary AR(1) process
`z_t = rho z_{t-1} + sqrt(1 - rho^2) eta_t` (per-variable `autocorr`,
`size_autocorr` for the size score). Categorical variables keep their
previous level with probability `cat_persistence`, and nested
classifications are re-derived from `cat_lookup` so that they stay
consistent (e.g. NUTS2 inside NUTS1). Group membership (e.g.
`TF8 x COUNTRY`) is kept fixed for each farm.
