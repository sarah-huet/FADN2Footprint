# Stack multiple countries of EU FADN data into combined tables

After stacking years with `stack_yearly_tables()`, this function binds
country-level tables into a single named list of data frames, adding a
`country_col` column so that downstream functions can distinguish
countries.

## Usage

``` r
h_stack_country_tables(country_data, country_col = "COUNTRY")
```

## Arguments

- country_data:

  A named list where each element is itself a named list of data frames
  for one country. Names should be country codes (e.g., `"FR"`, `"DE"`,
  `"IT"`). Each country element can already contain a `YEAR` column from
  prior use of `stack_yearly_tables()`.

- country_col:

  Character. Name of the country column to create. Defaults to
  `"COUNTRY"`.

## Value

A named list of data frames (one per table type), each containing all
countries (and years if previously stacked) with an added `country_col`
column.

## Examples

``` r
if (FALSE) { # \dontrun{
# 1. Stack years within each country
FR_tables <- stack_yearly_tables(
  list("2018" = FR_18_raw, "2019" = FR_19_raw, "2020" = FR_20_raw),
  year_col = "YEAR"
)
DE_tables <- stack_yearly_tables(
  list("2018" = DE_18_raw, "2019" = DE_19_raw),
  year_col = "YEAR"
)

# 2. Stack countries
FADN_raw <- stack_country_tables(
  list("FR" = FR_tables, "DE" = DE_tables),
  country_col = "COUNTRY"
)
} # }
```
