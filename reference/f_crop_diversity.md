# Function to estimate crop diversity based on FADN data `crop_diversity` Create a tibble with the following variables: 'farm_id', 'land_use_type', 'Shannon', 'crop_nb_LU'

Function to estimate crop diversity based on FADN data `crop_diversity`
Create a tibble with the following variables: 'farm_id',
'land_use_type', 'Shannon', 'crop_nb_LU'

## Usage

``` r
f_crop_diversity(object, overwrite = FALSE)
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

- crop_nb_pLU: number of crop per land use type (i.e., arable or
  grassland)

- Shannon: the Shannon index per land use type

- R_Simpson: the reciprocal Simpson index per land use type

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
f_crop_diversity(object = fadn_fict_obj)
#> Error: object 'fadn_fict_obj' not found
```
