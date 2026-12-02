# EUROSTAT electricity prices (€/kWh, annual mean from semester data)

Country-level electricity price time series derived from an EUROSTAT
export of dataset `NRG_PC_205`. Values are extracted from a custom Excel
spreadsheet bundled with the package and processed for use in
**FADN2Footprint** (e.g., energy cost proxies and footprint accounting
steps requiring electricity price assumptions).

The source table provides prices per semester (S1, S2). This dataset
aggregates semester values into an annual mean electricity price per
country and year.

Units are **euros per kilowatt-hour** (\\€ / kWh\\).

## Usage

``` r
data(EUROSTAT_elec_price)
```

## Format

A tibble/data frame with one row per country-year combination and 3
columns:

- `Country_ISO_3166_1_A3`:

  Country code (ISO 3166-1 alpha-3).

- `YEAR`:

  Year (character).

- `euro_kWh`:

  Annual mean electricity price in \\€ / kWh\\ (numeric), computed as
  the mean of S1 and S2 when available.

## Source

EUROSTAT dataset *Electricity prices* `NRG_PC_205` (processed via a
custom Excel export stored in the package at
`inst/ext_data/EUROSTAT_prices/EUROSTAT_nrg_pc_205__custom_17738899_spreadsheet.xlsx`).

## Details

Processing steps (as implemented in the data-creation script):

1.  Read range `A12:AK56` from `Sheet 7` of the custom EUROSTAT export.

2.  Drop non-data header rows (e.g. `"GEO (Labels)"`).

3.  Convert price columns to numeric (suppressing coercion warnings).

4.  Map country labels to ISO3 codes using `data_extra$country_names`.

5.  Pivot semester columns (e.g. `YYYY-S1`, `YYYY-S2`) to long format.

6.  Compute annual means by country and year.

## Examples

``` r
data(EUROSTAT_elec_price)
str(EUROSTAT_elec_price)
#> tibble [540 × 3] (S3: tbl_df/tbl/data.frame)
#>  $ Country_ISO_3166_1_A3: chr [1:540] "BEL" "BEL" "BEL" "BEL" ...
#>  $ YEAR                 : chr [1:540] "2007" "2008" "2009" "2010" ...
#>  $ euro_kWh             : num [1:540] 0.115 0.123 0.132 0.128 0.135 ...
head(EUROSTAT_elec_price)
#> # A tibble: 6 × 3
#>   Country_ISO_3166_1_A3 YEAR  euro_kWh
#>   <chr>                 <chr>    <dbl>
#> 1 BEL                   2007     0.115
#> 2 BEL                   2008     0.123
#> 3 BEL                   2009     0.132
#> 4 BEL                   2010     0.128
#> 5 BEL                   2011     0.135
#> 6 BEL                   2012     0.132
```
