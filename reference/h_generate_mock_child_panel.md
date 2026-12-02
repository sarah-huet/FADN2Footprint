# Generate a mock child table (several rows per farm) following a farm panel

For national FADN formats storing crops, animals or products as several
rows per farm (e.g. French RICA `veg`, `ani`, `pan` tables). Rows belong
to a farm of `parent_latent` and live as long as that farm stays in the
sample: rows of staying farms are carried over (AR(1) on latent scores,
categorical persistence), new farms receive new rows. The latent score
of every row loads on its farm's size score, so that bigger farms have
larger areas, herds and outputs in every table.

## Usage

``` r
h_generate_mock_child_panel(
  parent_latent,
  rows_per_parent,
  continuous_stats = NULL,
  categorical_stats = NULL,
  dependence = NULL,
  parent_id_col = "ID",
  year_col = "YEAR",
  min_one_row = rows_per_parent >= 1,
  seed = 42
)
```

## Arguments

- parent_latent:

  data.frame with `parent_id_col`, `year_col` and `.size`, as returned
  in `attr(x, "latent")` by
  [`h_generate_mock_panel()`](https://sarah-huet.github.io/FADN2Footprint/reference/h_generate_mock_panel.md).

- rows_per_parent:

  Mean number of rows per farm (dimensionless).

- continuous_stats, categorical_stats:

  Ungrouped descriptive statistics of the table, as in
  [`h_generate_mock_data()`](https://sarah-huet.github.io/FADN2Footprint/reference/h_generate_mock_data.md).

- dependence:

  Dependence list (see
  [`h_generate_mock_panel()`](https://sarah-huet.github.io/FADN2Footprint/reference/h_generate_mock_panel.md);
  `retention` and `cor_core` are not used). By default all variables of
  a row belong to one family, so that e.g. area and production of a crop
  row are correlated through `family_cor`.

- parent_id_col, year_col:

  Names of the farm identifier and year columns.

- min_one_row:

  If `TRUE`, every farm gets at least one row (otherwise rows are
  assigned to a subset of farms when `rows_per_parent < 1`). Farms
  receive rows with probability increasing with their size score.

- seed:

  Random seed.

## Value

A data.frame with `parent_id_col`, `year_col` and the simulated
variables (units of the descriptive statistics).
