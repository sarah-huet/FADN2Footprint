# Create a template Excel file for national-to-EU FADN dictionary

Generates a pre-populated Excel workbook the user must fill to define
the mapping between a national FADN and the EU FADN standard. The
workbook contains a `variable_pattern` sheet (suffix mapping that drives
the pivot), a `category_pattern` sheet (product code mapping), a
`manual_matches` sheet (farm-level variables), and reference sheets.

## Usage

``` r
h_create_dictionary_template(
  output_path = "dictionary_conversion.xlsx",
  raw_tables,
  id_cols = "IDENT",
  table_config,
  data_extra,
  national_code_col = "RICA_code_number",
  overwrite = FALSE
)
```

## Arguments

- output_path:

  Character. File path for the output Excel workbook.

- raw_tables:

  Named list of data frames - the raw national FADN tables.

- id_cols:

  Character vector. Column name(s) identifying individual farms (e.g.,
  `c("IDENT")`). These columns are preserved as-is in the output and
  used as grouping keys during pivoting.

- table_config:

  Named list mapping each product group to its table name and code
  column. Names must be `"CROPS"`, `"LIVESTOCK"`,
  `"ANIMAL PRODUCTS AND SERVICES"`. Each element is a list with `table`
  (name in `raw_tables`) and `code_col` (column name holding the product
  code).

- data_extra:

  List with elements `crops`, `livestock`, `output`, each containing
  columns `FADN_code_letter` and the column named by
  `national_code_col`.

- national_code_col:

  Character. Column name in `data_extra` tables that holds the national
  product codes. Multiple codes are pipe-delimited.

- overwrite:

  Logical. Overwrite existing file? Default `FALSE`.

## Value

Invisibly returns the output path.
