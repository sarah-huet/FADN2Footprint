# Intermediate functions n°1 for the estimation of BVI for crops `data_for_BVIAS` Create a tibble with the following variables: "farm_id", "crop", "land_use_type", "metric_code", "value", "max", "x_norm", "org_farming"

Intermediate functions n°1 for the estimation of BVI for crops
`data_for_BVIAS` Create a tibble with the following variables:
"farm_id", "crop", "land_use_type", "metric_code", "value", "max",
"x_norm", "org_farming"

## Usage

``` r
data_for_BVIAS(object, ...)
```

## Arguments

- object:

  a FADN2Footprint object

- ...:

  Additional arguments passed to
  [`infer_practices`](https://sarah-huet.github.io/FADN2Footprint/reference/infer_practices.md).

## Value

a tibble

## Examples

``` r
data("mock_data", package = "FADN2Footprint")
dairy_row <- which(
  as.character(mock_data$fadn_fict$TF14) == "45" &
    as.numeric(mock_data$fadn_fict$YEAR) >= 2017
)[1]
fadn_fict <- mock_data$fadn_fict[
  dairy_row, ,
  drop = FALSE
]
fadn_fict_obj = data_4FADN2Footprint(fadn_fict)
#> FADN2Footprint has only been validated for cereals (TF14=15) and dairy farms (TF14=45).
#> 
#>     Results for other types may be unreliable. Consider filtering your data first.
#> Error in dplyr::filter(var_dict, !is.na(needed_in_FADN2Footprint) & !is.na(var_user)): ℹ In argument: `!is.na(needed_in_FADN2Footprint) & !is.na(var_user)`.
#> Caused by error:
#> ! object 'var_user' not found
data_for_BVIAS(object = fadn_fict_obj, account_pseudoherd = FALSE)
#> Error: object 'fadn_fict_obj' not found
```
