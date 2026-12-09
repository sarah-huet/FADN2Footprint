# Function to estimate feed value `f_feed_value` Estimate the feed value based on EUROSTAT feed stuff prices

Function to estimate feed value `f_feed_value` Estimate the feed value
based on EUROSTAT feed stuff prices

## Usage

``` r
f_feed_value(object)
```

## Arguments

- object:

  An object of class
  [`FADN2Footprint`](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-package.md).

## Value

A list with two elements:

- feed_price_country_year:

  Data frame with feed price per country and year.

- feed_price_year:

  Data frame with average feed price per year across countries.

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
f_feed_value(object = fadn_fict_obj)
#> Error: object 'fadn_fict_obj' not found
```
