# Function to estimate agricultural practices based on FADN data `infer_practices` Create a tibble with 4 variables: 'farm_id', 'land_use_type', 'crop', 'A.4.3'

Function to estimate agricultural practices based on FADN data
`infer_practices` Create a tibble with 4 variables: 'farm_id',
'land_use_type', 'crop', 'A.4.3'

## Usage

``` r
infer_practices(object, overwrite = FALSE, account_pseudoherd = TRUE, ...)
```

## Arguments

- object:

  An object of class
  [`FADN2Footprint`](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-package.md).

- overwrite:

  Logical (default FALSE). If FALSE and cached results exist, the
  function returns the cached object and no recomputation is performed.
  If TRUE, existing cached GHGE results are ignored and computations are
  re-run.

- account_pseudoherd:

  Logical. Whether to compute pseudo-herd practices.

- ...:

  Additional arguments reserved for future extensions.

## Value

a tibble

## Examples

``` r
data("mock_data", package = "FADN2Footprint")
fadn_fict <- mock_data$fadn_fict[
  which(as.numeric(mock_data$fadn_fict$YEAR) >= 2017)[1], ,
  drop = FALSE
]
fadn_fict_obj = data_4FADN2Footprint(fadn_fict)
#> FADN2Footprint has only been validated for cereals (TF14=15) and dairy farms (TF14=45).
#> 
#>     Results for other types may be unreliable. Consider filtering your data first.
#> Error in dplyr::filter(var_dict, !is.na(needed_in_FADN2Footprint) & !is.na(var_user)): ℹ In argument: `!is.na(needed_in_FADN2Footprint) & !is.na(var_user)`.
#> Caused by error:
#> ! object 'var_user' not found
infer_practices(object = fadn_fict_obj)
#> Error: object 'fadn_fict_obj' not found
```
