# Read a filled conversion dictionary from Excel

Read a filled conversion dictionary from Excel

## Usage

``` r
h_read_dictionary(dictionary_path)
```

## Arguments

- dictionary_path:

  Path to the filled Excel workbook.

## Value

A list with elements:

- variable_pattern:

  Tibble of suffix mappings by group

- category_pattern:

  Tibble of product code mappings

- manual_matches:

  Tibble of farm-level variable mappings

- value_mappings:

  Optional categorical code crosswalks with columns fadn_variable,
  national_value and fadn_value (dimensionless codes).

- unit_conversion:

  Tibble of code-specific unit conversions
