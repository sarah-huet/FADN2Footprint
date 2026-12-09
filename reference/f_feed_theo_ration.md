# Function to estimate theoretical rations of feed by livestock category `f_feed_theo_ration` Estimate the theoretical herd ration of the farm per livestock category and per crop using the total amount of dry matter per livestock category in AROPAJ and the total dry matter per crop in Sailley.

Function to estimate theoretical rations of feed by livestock category
`f_feed_theo_ration` Estimate the theoretical herd ration of the farm
per livestock category and per crop using the total amount of dry matter
per livestock category in AROPAJ and the total dry matter per crop in
Sailley.

## Usage

``` r
f_feed_theo_ration(object)
```

## Arguments

- object:

  An object of class
  [`FADN2Footprint`](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-package.md).

## Value

A list with the following data frames:

- AROPAJ_ref_ration: reference total amount of feed per livestock
  category (in ton of dry matter per livestock unit per year)

- Sailley_ref_feed_allocation: reference total amount of feed per crop
  and herd orientation (e.g., milk, meat) (in ton of dry matter per
  year)

- feed_value: reference feed price information (see th_feed_value)

- th_feed_ration: the theoretical ration of each farm herd (for each
  crop, in total ton of dry matter per year and in ton of dry matter per
  livestock unit per year)

- th_feed_value: the theoretical feed value per crop and feed type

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
f_feed_theo_ration(object = fadn_fict_obj)
#> Error: object 'fadn_fict_obj' not found
```
