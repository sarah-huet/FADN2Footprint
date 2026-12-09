# Function to estimate off-farm animals of the sheep herd based on FADN data `f_pseudoherd_sheep` Estimate off-farm animals of the sheep herd

Function to estimate off-farm animals of the sheep herd based on FADN
data `f_pseudoherd_sheep` Estimate off-farm animals of the sheep herd

## Usage

``` r
f_pseudoherd_sheep(object, overwrite = FALSE)
```

## Arguments

- object:

  a FADN2Footprint object

- overwrite:

  logical, force recomputation

## Value

A list with rearing parameters and a pseudo-herd tibble containing
equilibrium animal numbers for milk and meat activities (in heads).

## Examples

``` r
data("mock_data", package = "FADN2Footprint")
fadn_fict <- mock_data$fadn_fict[
  which(as.numeric(mock_data$fadn_fict$YEAR) >= 2017)[1], ,
  drop = FALSE
]
fadn_fict_obj <- data_4FADN2Footprint(fadn_fict)
#> FADN2Footprint has only been validated for cereals (TF14=15) and dairy farms (TF14=45).
#> 
#>     Results for other types may be unreliable. Consider filtering your data first.
#> Error in dplyr::filter(var_dict, !is.na(needed_in_FADN2Footprint) & !is.na(var_user)): ℹ In argument: `!is.na(needed_in_FADN2Footprint) & !is.na(var_user)`.
#> Caused by error:
#> ! object 'var_user' not found
f_pseudoherd_sheep(object = fadn_fict_obj)
#> Error: object 'fadn_fict_obj' not found
```
