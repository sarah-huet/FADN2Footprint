# Function to estimate off-farm animals of the poultry herd based on FADN data `f_herd_rearing_param_poultry` Estimate off-farm animals of the poultry herd

Function to estimate off-farm animals of the poultry herd based on FADN
data `f_herd_rearing_param_poultry` Estimate off-farm animals of the
poultry herd

## Usage

``` r
f_herd_rearing_param_poultry(object)
```

## Arguments

- object:

  a FADN2Footprint object

## Value

A tibble with, for each livestock category:

- Q_obs: the number of animals observed in the farm (in number of heads)

- Q_obs_pseudo: the number of animals of the pseudo-herd (in number of
  heads)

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
f_herd_rearing_param_poultry(object = fadn_fict_obj)
#> Error: object 'fadn_fict_obj' not found
```
