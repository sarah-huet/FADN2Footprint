# Stack multiple years of national FADN raw data into combined tables

National FADN data typically come as separate files per year. This
helper binds them into a single named list of data frames (one per table
type), adding a `YEAR` column so that `pivot_national_fadn()` can
distinguish years via `id_cols`.

## Usage

``` r
h_stack_yearly_tables(yearly_data, year_col = "YEAR")
```

## Arguments

- yearly_data:

  A named list where each element is itself a named list of data frames
  for one year (i.e., the structure you get from reading one year of raw
  files). Names should be year labels (e.g., `"2018"`).

- year_col:

  Character. Name of the year column to create. Defaults to `"YEAR"`.

## Value

A named list of data frames (one per table type), each containing all
years stacked with an added `year_col` column.

## Examples

``` r
if (FALSE) { # \dontrun{
yearly_data <- list(
  "2018" = list(rica = rica18, veg = veg18, ani = ani18, pan = pan18),
  "2019" = list(rica = rica19, veg = veg19, ani = ani19, pan = pan19),
  "2020" = list(rica = rica20, veg = veg20, ani = ani20, pan = pan20)
)
raw_tables <- stack_yearly_tables(yearly_data)
} # }
```
