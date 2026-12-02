# Parse and Structure Farm-Level Data from Harmonised FADN Input

An internal function that extracts and cleans farm-level variables from
a harmonised FADN data frame, and harmonises country naming conventions
by matching the `COUNTRY` column against a reference table. The result
is a tidy farm-level dataset enriched with standardised country
identifiers.

## Usage

``` r
.parse_farm_data(df_harmonized, id_cols)
```

## Arguments

- df_harmonized:

  A [`tibble`](https://tibble.tidyverse.org/reference/tibble.html) or
  [`data.frame`](https://rdrr.io/r/base/data.frame.html) containing
  harmonised FADN variables in wide format. Must include at minimum the
  columns specified in `id_cols` and `COUNTRY`.

- id_cols:

  A `character` vector of column names used as farm × year identifiers
  (e.g., `c("FADN_ID", "YEAR")`).

## Value

A [`tibble`](https://tibble.tidyverse.org/reference/tibble.html) with
one row per farm × year, containing:

- ...:

  Traceability identifier columns (`id_cols`).

- COUNTRY:

  `character`. Country identifier as provided in the input data.

- NUTS, NUTS2, NUTS3:

  `character`. NUTS region codes (where available).

- SYS02:

  `numeric`. Farm representativeness weight.

- TF_SUBP4, TF14, TF8:

  `integer`. Type of farming codes at different aggregation levels.

- SIZC:

  `integer`. Economic size class.

- SE131:

  `numeric`. Total farm output (EUR yr\\^{-1}\\).

- ORGANIC:

  `logical`. `TRUE` if the farm is certified organic or in conversion to
  organic farming.

- PACAGE, SIRET, DEPCOM:

  `character`. French administrative identifiers (where available).

- ...:

  Additional country reference columns from `data_extra$country_names`
  (e.g., `Country_ISO_3166_1_A3`, `country_eu`).

## Details

### Step 1 — Variable Selection and Cleaning

The following variable groups are selected from `df_harmonized`:

- **Identifiers** (`id_cols`): farm × year traceability columns.

- **French administrative identifiers**: `PACAGE`, `SIRET`, `DEPCOM`
  (where available).

- **Localisation**: `COUNTRY`, `NUTS` region codes.

- **Farm representativeness weight**: `SYS02`.

- **Type of farming**: `TF_SUBP4`, `TF14`, `TF8` (FADN typology at
  different aggregation levels).

- **Economic size class**: `SIZC`.

- **Total output**: `SE131` (EUR, FADN Standard Results).

- **Organic farming certification**: `ORGANIC`, recoded as a logical:
  `TRUE` if certified organic (code `2`) or in conversion (code `4`),
  `FALSE` otherwise.

## Note

- The PDO (Protected Designation of Origin) certification variable is
  intentionally excluded due to poor registration quality in several
  national datasets (e.g., absent from the French FADN for 2016–2018).

- Country name harmonisation uses a best-match strategy: the naming
  convention (`country_eu`, `Country_ISO_3166_1_A3`, or `country_FADN`)
  with the highest number of matching values in the `COUNTRY` column is
  selected automatically. A warning is issued if no match is found.

- A message listing all recognised FADN variable descriptions present in
  the output is printed via
  [`message`](https://rdrr.io/r/base/message.html).

### Step 2 — Country Name Harmonisation

The `COUNTRY` column may follow different naming conventions depending
on the FADN data source (national vs. EU FADN). The function identifies
the best-matching convention by counting overlaps with
`data_extra$country_names` and joins the full reference table to enrich
the output with standardised country identifiers (ISO 3166-1 A3, EU FADN
code, etc.).

## See also

[`.parse_crop_data`](https://sarah-huet.github.io/FADN2Footprint/reference/dot-parse_crop_data.md),
[`.parse_herd_data`](https://sarah-huet.github.io/FADN2Footprint/reference/dot-parse_herd_data.md),
[`data_4FADN2Footprint`](https://sarah-huet.github.io/FADN2Footprint/reference/data_4FADN2Footprint.md),
[`data_extra`](https://sarah-huet.github.io/FADN2Footprint/reference/data_extra.md)
