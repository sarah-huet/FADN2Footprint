# Weekly Oil Bulletin fuel prices (without taxes), by country and year

Reference fuel price time series derived from the European Commission
**Weekly Oil Bulletin (WOB)** historical files, processed for use in
**FADN2Footprint** (e.g., cost proxies for energy use and related
footprint accounting).

The dataset provides annual average prices **without taxes** (WOT) for:

- automotive gas oil (road diesel),

- heating gas oil.

Coverage is **2004–2022** (as constructed by the data-creation script):

- 2005–2022: extracted from `Oil_Bulletin_Prices_History.xlsx` (sheets
  `wotax_ctr_road` and `wotax_ctr_heat`).

- 2004: reconstructed from one Excel file per country (weekly
  observations), aggregated to annual means and converted to \\€ / L\\.

Country identifiers from WOB (`country_eu`, e.g. `"EL"` for Greece) are
mapped to the package's FADN country codes (`COUNTRY`) using
`data_extra$country_names`. Special cases are handled (`GR -> EL`,
`GB -> UK`) to match Eurostat/WOB conventions in older files.

## Usage

``` r
data(ref_fuel_wob)
```

## Format

A data frame with one row per country-year and the following columns:

- `COUNTRY`:

  Country code as used in FADN inputs (`country_FADN`).

- `country_eu`:

  EU/WOB country code (e.g. `FR`, `DE`, `EL`).

- `YEAR`:

  Year (character).

- `PFUEL_ROAD`:

  Automotive gas oil price without tax, in \\€ / L\\ (annual mean).

- `PFUEL_HEAT`:

  Heating gas oil price without tax, in \\€ / L\\ (annual mean).

## Source

European Commission, DG Energy, Weekly Oil Bulletin (WOB), historical
price files (without taxes), as downloaded on **2022-11-04** and stored
locally in the project raw-data folders (see script paths
`data_raw/ref_fuel/...`).

## Details

Data-processing notes (as implemented in the script):

1.  Zeros in the 2005+ history tables are treated as missing values
    (`NA`).

2.  The 2005–2022 tables are reshaped from wide (years as columns) to
    long (one row per country-year).

3.  For 2004, weekly observations are filtered to year 2004, averaged by
    country, and converted from \\€ / 1000\\ L\\ to \\€ / L\\ via
    division by 1000.

4.  The final dataset is the row-bind of the 2004 and 2005–2022 blocks,
    sorted by `COUNTRY` and `YEAR`.

## Examples

``` r
data(ref_fuel_wob)
str(ref_fuel_wob)
#> tibble [529 × 5] (S3: tbl_df/tbl/data.frame)
#>  $ COUNTRY   : chr [1:529] "BEL" "BEL" "BEL" "BEL" ...
#>  $ country_eu: chr [1:529] "BE" "BE" "BE" "BE" ...
#>  $ YEAR      : chr [1:529] "2004" "2005" "2006" "2007" ...
#>  $ PFUEL_ROAD: num [1:529] 0.353 0.47 0.515 0.519 0.68 ...
#>  $ PFUEL_HEAT: num [1:529] 0.28 0.4 0.451 0.46 0.623 ...
head(ref_fuel_wob)
#> # A tibble: 6 × 5
#>   COUNTRY country_eu YEAR  PFUEL_ROAD PFUEL_HEAT
#>   <chr>   <chr>      <chr>      <dbl>      <dbl>
#> 1 BEL     BE         2004       0.353      0.280
#> 2 BEL     BE         2005       0.470      0.400
#> 3 BEL     BE         2006       0.515      0.451
#> 4 BEL     BE         2007       0.519      0.460
#> 5 BEL     BE         2008       0.680      0.623
#> 6 BEL     BE         2009       0.435      0.392
```
