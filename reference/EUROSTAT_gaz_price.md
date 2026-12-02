# EUROSTAT natural gas prices (€/GJ, annual mean from semester data)

Country-level natural gas price time series derived from EUROSTAT
dataset `NRG_PC_203`. Values are extracted from a custom EUROSTAT Excel
export and processed for use in **FADN2Footprint** (e.g., energy cost
proxies and footprint accounting steps requiring gas price assumptions).

The source table provides prices per semester (S1, S2). This dataset
aggregates semester values into an annual mean price per country and
year.

Units are **euros per gigajoule** (\\€ / GJ\\), reported in **gross
calorific value (GCV)** terms, as indicated in the extraction script.

## Usage

``` r
data(EUROSTAT_gaz_price)
```

## Format

A tibble/data frame with one row per country-year combination and 3
columns:

- `Country_ISO_3166_1_A3`:

  Country code (ISO 3166-1 alpha-3).

- `YEAR`:

  Year (character).

- `euro_GJ`:

  Annual mean gas price in \\€ / GJ\\ (numeric), computed as the mean of
  S1 and S2 when available.

## Source

EUROSTAT dataset *Natural gas prices* `NRG_PC_203`.
[doi:10.2908/NRG_PC_203](https://doi.org/10.2908/NRG_PC_203) (processed
via a custom Excel export stored in the package).

## Details

Processing steps (as implemented in the data-creation script):

1.  Read range `A12:AK50` from `Sheet 16` of the custom EUROSTAT export.

2.  Drop non-data header rows (e.g. `"GEO (Labels)"`).

3.  Convert price columns to numeric (suppressing coercion warnings).

4.  Map country labels to ISO3 codes using `data_extra$country_names`.

5.  Pivot semester columns (e.g. `YYYY-S1`, `YYYY-S2`) to long format.

6.  Compute annual means by country and year.

## Examples

``` r
data(EUROSTAT_gaz_price)
str(EUROSTAT_gaz_price)
#> tibble [468 × 3] (S3: tbl_df/tbl/data.frame)
#>  $ Country_ISO_3166_1_A3: chr [1:468] "BEL" "BEL" "BEL" "BEL" ...
#>  $ YEAR                 : chr [1:468] "2007" "2008" "2009" "2010" ...
#>  $ euro_GJ              : num [1:468] 9.46 12.05 10.52 9.75 11.11 ...
head(EUROSTAT_gaz_price)
#> # A tibble: 6 × 3
#>   Country_ISO_3166_1_A3 YEAR  euro_GJ
#>   <chr>                 <chr>   <dbl>
#> 1 BEL                   2007     9.46
#> 2 BEL                   2008    12.0 
#> 3 BEL                   2009    10.5 
#> 4 BEL                   2010     9.75
#> 5 BEL                   2011    11.1 
#> 6 BEL                   2012    11.7 
```
