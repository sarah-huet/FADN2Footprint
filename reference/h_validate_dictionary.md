# Validate a conversion dictionary

Validate a conversion dictionary

## Usage

``` r
h_validate_dictionary(
  dictionary_path,
  raw_tables = NULL,
  id_cols = "IDENT",
  table_config = NULL,
  verbose = TRUE
)
```

## Arguments

- dictionary_path:

  Path to the filled Excel workbook.

- raw_tables:

  Named list of raw national FADN data frames.

- id_cols:

  Identifier variables (e.g., ID, YEAR, COUNTRY)

- table_config:

  Named list mapping product groups to table/code_col.

- verbose:

  Logical. Print report? Default `TRUE`.

## Value

A list of issues (invisibly).
