# Constructor: Build a `FADN2Footprint` object from raw FADN data

Creates a standardized
[FADN2Footprint](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-class.md)
object from (EU or national) raw FADN microdata. The constructor (i)
optionally removes numeric columns that contain only zeros, (ii) infers
the naming/version scheme of the provided FADN variables using
`var_dict`, (iii) harmonizes column names to the `var_common` convention
when needed, and (iv) parses the input dataset into internal tables
(farm, crop, herd, inputs, outputs). A `traceability` slot is populated
to keep track of key transformations (e.g., removed columns, mapping
decisions).

## Usage

``` r
data_4FADN2Footprint(
  df,
  landscape_metrics = NULL,
  var_dict = dict_FADN,
  id_cols = c("ID", "YEAR", "COUNTRY"),
  ...
)
```

## Arguments

- df:

  A `data.frame` containing raw FADN data at farm-year level (wide
  format), including identifiers (see `id_cols`) and the variables
  required by FADN2Footprint according to `var_dict`.

- landscape_metrics:

  Optional. A `data.frame` containing landscape metrics (e.g., hedge
  density, mean field size, ground cover). If provided, it is stored in
  the `landscape_metrics` slot and may later be used for practice
  indicators and footprint calculations.

- var_dict:

  A `data.frame` mapping variable names across FADN versions to a common
  naming scheme. Must include at least a `var_common` column. Can
  additionally include `var_pre2014`, `var_post2014`, and/or `var_user`
  (user-defined variables). If `NULL`, the internal dataset `dict_FADN`
  is used.

- id_cols:

  A character vector giving the identifier column names present in `df`.
  Must include at least `"ID"`, `"YEAR"`, and `"COUNTRY"`. Defaults to
  `c("ID", "YEAR", "COUNTRY")`.

- ...:

  Reserved for future extensions.

## Value

An S4 object of class
[FADN2Footprint](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-class.md).

## Details

The returned object is an S4 instance of class
[FADN2Footprint](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-class.md)
with the following main slots:

- `farm`: parsed farm characteristics table.

- `crop`: parsed crop/activity table.

- `herd`: parsed livestock/herd table.

- `input`: parsed input-use table (restricted to supported inputs).

- `output`: a list of parsed output components.

- `landscape_metrics`: user-provided landscape metrics (or `NULL`).

- `practices`: initialized list of practice indicators (mostly `NULL`).

- `footprints`: initialized list of footprint results (mostly `NULL`).

- `traceability`: list capturing version detection and mapping/removal
  logs.

## See also

[FADN2Footprint](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-class.md)

## Examples

``` r
data("mock_data", package = "FADN2Footprint")
data("dict_FADN", package = "FADN2Footprint")
my_FADN_data <- mock_data$fadn_fict[
  which(as.numeric(mock_data$fadn_fict$YEAR) >= 2017)[1], ,
  drop = FALSE
]

my_object <- data_4FADN2Footprint(
  df = my_FADN_data,
  var_dict = dict_FADN,
  id_cols = c("ID", "YEAR", "COUNTRY")
)
#> FADN2Footprint has only been validated for cereals (TF14=15) and dairy farms (TF14=45).
#> 
#>     Results for other types may be unreliable. Consider filtering your data first.
#> Error in dplyr::filter(var_dict, !is.na(needed_in_FADN2Footprint) & !is.na(var_user)): ℹ In argument: `!is.na(needed_in_FADN2Footprint) & !is.na(var_user)`.
#> Caused by error:
#> ! object 'var_user' not found

my_object
#> Error: object 'my_object' not found
```
