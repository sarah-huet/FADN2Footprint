# Function to estimate hedge density based on FADN and LPIS data `mean_field_size` Create a tibble with the following variables: 'farm_id', 'land_use_type', 'mean_field_size'

Function to estimate hedge density based on FADN and LPIS data
`mean_field_size` Create a tibble with the following variables:
'farm_id', 'land_use_type', 'mean_field_size'

## Usage

``` r
f_mean_field_size(object, overwrite = FALSE)
```

## Arguments

- object:

  a FADN2Footprint object

- overwrite:

  Logical (default FALSE). If FALSE and cached results exist, the
  function returns the cached object and no recomputation is performed.
  If TRUE, existing cached GHGE results are ignored and computations are
  re-run.

## Value

A tibble with:

- mean_field_size: average of hedge linear meter per hectare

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
f_mean_field_size(object = fadn_fict_obj)
#> Error: object 'fadn_fict_obj' not found
```
