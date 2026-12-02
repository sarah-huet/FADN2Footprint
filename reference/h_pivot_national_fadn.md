# Pivot and convert a national FADN to EU FADN format

Pivot and convert a national FADN to EU FADN format

## Usage

``` r
h_pivot_national_fadn(
  raw_tables,
  dict_conversion,
  table_config,
  id_cols = "IDENT"
)
```

## Arguments

- raw_tables:

  Named list of raw national FADN data frames.

- dict_conversion:

  A `fadn_dictionary` object from `read_dictionary()`. Optional
  `value_mappings` recode categorical values after renaming; unmapped
  non-missing codes cause an error. Units otherwise remain those
  specified by the dictionary's unit conversions. Numeric
  `manual_matches` mapping to the same FADN variable are summed by
  farm-year after each source's unit conversion, including across
  tables. Missing numeric values are ignored (an all-missing source
  group sums to zero), and absent source columns produce a warning.
  Repeated categorical destinations are rejected rather than summed.

- table_config:

  Named list mapping product groups to table/code_col.

- id_cols:

  Character vector. Column name(s) identifying individual farms (e.g.,
  `c("IDENT")`). These columns are preserved as-is in the output and
  used as grouping keys during pivoting.

## Value

A single wide data frame in EU FADN format (one row per farm).
Categorical codes are dimensionless; measurement units follow the
dictionary. French purchased grazing-feed values are in EUR:
`AUTAC + HERAC` yields `IGRFEDCNCTRPUR_V`, and `AUTAG + HERAG` yields
`IGRFEDCRSPUR_V` when specified in the conversion dictionary.
