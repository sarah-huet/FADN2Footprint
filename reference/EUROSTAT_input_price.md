# EUROSTAT input prices for feed and other agricultural inputs (€/tonne)

Harmonised input price time series extracted from a custom EUROSTAT
spreadsheet and transformed to support **FADN2Footprint** costing and
allocation steps (e.g., feed cost proxies or price-based allocation
keys).

The dataset is built by reading selected sheets from an EUROSTAT Excel
export, extracting yearly prices (2014–2024) by country, mapping country
labels to ISO3 codes using `data_extra$country_names`, and standardising
units from \\€ / 100\\ kg\\ to \\€ / tonne\\.

Missing values are imputed by the (country) mean over available years
within the processed table.

## Usage

``` r
data(EUROSTAT_input_price)
```

## Format

A tibble/data frame where each row is a (country, input) observation
with one column per year.

- `Country_ISO_3166_1_A3`:

  Country code (ISO 3166-1 alpha-3).

- `2014`...`2024`:

  Annual price in *euros per tonne* (numeric).

- `EUROSTAT_feedstuff`:

  Input product name (sanitised, underscores) extracted from the sheet
  title cell.

## Source

EUROSTAT custom Excel export stored in the package at
`inst/ext_data/EUROSTAT_prices/EUROSTAT_apri_ap_ina__custom_16862102_spreadsheet.xlsx`
(multiple sheets).

## Details

Processing steps (as implemented in the data-creation script):

1.  Read the input/product label from cell `C7` of each selected sheet.

2.  Read country-by-year prices from range `A9:W37`.

3.  Keep `TIME` plus year columns 2014–2024; drop header rows.

4.  Convert ":" to `NA` and coerce to numeric; multiply by 10 to convert
    from \\€ / 100\\ kg\\ to \\€ / tonne\\.

5.  Join to `data_extra$country_names` to obtain ISO3 country codes.

6.  Impute remaining missing numeric values by the mean (within each
    numeric column).

## Examples

``` r
data(EUROSTAT_input_price)
str(EUROSTAT_input_price)
#> tibble [351 × 13] (S3: tbl_df/tbl/data.frame)
#>  $ 2014                 : num [1:351] 190 159 150 180 161 ...
#>  $ 2015                 : num [1:351] 182 151 143 168 155 ...
#>  $ 2016                 : num [1:351] 167 147 130 153 136 ...
#>  $ 2017                 : num [1:351] 173 153 138 164 148 ...
#>  $ 2018                 : num [1:351] 186 154 151 179 167 ...
#>  $ 2019                 : num [1:351] 192 166 161 192 166 ...
#>  $ 2020                 : num [1:351] 195 171 151 181 169 ...
#>  $ 2021                 : num [1:351] 240 215 184 224 215 ...
#>  $ 2022                 : num [1:351] 335 304 287 327 309 ...
#>  $ 2023                 : num [1:351] 270 270 221 260 207 ...
#>  $ 2024                 : num [1:351] 231 207 165 220 177 ...
#>  $ Country_ISO_3166_1_A3: chr [1:351] "BEL" "BGR" "CZE" "DNK" ...
#>  $ EUROSTAT_feedstuff   : chr [1:351] "fodder_wheat" "fodder_wheat" "fodder_wheat" "fodder_wheat" ...
# Example: subset one input and inspect the time series
subset(EUROSTAT_input_price, EUROSTAT_feedstuff == unique(EUROSTAT_feedstuff)[1])
#> # A tibble: 27 × 13
#>    `2014` `2015` `2016` `2017` `2018` `2019` `2020` `2021` `2022` `2023` `2024`
#>     <dbl>  <dbl>  <dbl>  <dbl>  <dbl>  <dbl>  <dbl>  <dbl>  <dbl>  <dbl>  <dbl>
#>  1   190.   182.   167.   173.   186.   192.   195.   240.   335.   270.   231.
#>  2   159.   151.   147.   153.   154.   166.   171.   215.   304.   270.   207.
#>  3   150.   143    130.   138.   151.   161.   151    184.   287    221.   165.
#>  4   180.   168    153.   164.   179.   192.   181    224.   327    260.   220.
#>  5   161    155.   136.   148.   167.   166.   169.   215.   309    207.   177.
#>  6   190.   182.   167.   173.   186.   192.   195.   240.   335.   270.   231.
#>  7   213.   207.   209.   193.   221    238.   233    275.   388.   308.   257.
#>  8   351.   345.   345.   339.   338.   341.   343.   375.   515.   503.   447.
#>  9   214.   211.   190.   201.   210.   216.   221    264.   377.   310.   252.
#> 10   198.   191.   175.   182.   193.   206.   211.   251    322    293.   251.
#> # ℹ 17 more rows
#> # ℹ 2 more variables: Country_ISO_3166_1_A3 <chr>, EUROSTAT_feedstuff <chr>
```
