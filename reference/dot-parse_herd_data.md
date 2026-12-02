# Parse and Structure Herd-Level Data from Harmonised FADN Input

An internal function that extracts, reshapes, and enriches livestock
herd variables from a harmonised FADN data frame into a tidy format with
one row per farm × year × livestock category. The function handles:

1.  Identification of valid FADN livestock codes from
    `data_extra$livestock`.

2.  Extraction and pivoting of herd variables from wide to long and back
    to wide format.

3.  Enrichment with livestock metadata (species, livestock unit
    coefficients).

4.  Calculation and imputation of average livestock units (`ALU`) and
    observed animal numbers (`Qobs`).

5.  Imputation of missing sales variables using fallback business rules.

## Usage

``` r
.parse_herd_data(df_harmonized, id_cols)
```

## Arguments

- df_harmonized:

  A [`tibble`](https://tibble.tidyverse.org/reference/tibble.html) or
  [`data.frame`](https://rdrr.io/r/base/data.frame.html) containing
  harmonised FADN variables in wide format, with column names following
  the convention `<FADN_code_letter>_<variable>` (e.g., `LCOWDAIR_AN`,
  `LPIGS_ALU`).

- id_cols:

  A `character` vector of column names used as farm × year identifiers
  (e.g., `c("FADN_ID", "YEAR")`).

## Value

A [`tibble`](https://tibble.tidyverse.org/reference/tibble.html) with
one row per farm × year × livestock category, containing:

- ...:

  Traceability identifier columns (`id_cols`).

- FADN_code_letter:

  `character`. FADN livestock category code.

- species:

  `character`. Livestock species from `data_extra$livestock`.

- livestock_unit_coef:

  `numeric`. Livestock unit conversion coefficient.

- AN:

  `numeric`. Average number of animals (head).

- ALU:

  `numeric`. Average livestock units (LU).

- Qobs:

  `numeric`. Observed number of animals (head), averaged across
  available stock variables.

- ON, CN:

  `numeric`. Opening and closing number of animals (head), where
  available.

- SSN, SSV:

  `numeric`. Slaughter sales: number (head) and value (EUR), imputed
  from total sales if missing.

- SRN, SRV:

  `numeric`. Replacement sales: number (head) and value (EUR),
  defaulting to `0` if missing.

## Details

### Step 1 — Livestock Code Identification

Valid livestock codes are extracted from `data_extra$livestock`,
retaining only entries with a non-missing `livestock_unit_coef`. Codes
are sorted by decreasing length to ensure correct regex matching when
codes share a common prefix. Aggregate codes ending in `_X` are
excluded.

### Step 2 — Extraction and Reshaping

Columns matching recognised livestock codes are selected from
`df_harmonized`, pivoted to long format, and the raw variable name is
split into `FADN_code_letter` and `variable` suffix using
[`extract`](https://tidyr.tidyverse.org/reference/extract.html). The
data are then pivoted back to wide format, yielding one row per farm ×
year × livestock category. Standard FADN variable suffixes include:

- `AN`: average number of animals (head).

- `ALU`: average livestock units.

- `ON`: opening number of animals (head).

- `CN`: closing number of animals (head).

- `SN`, `SSN`: total sales number / slaughter sales number (head).

- `SV`, `SSV`: total sales value / slaughter sales value (EUR).

- `SRN`, `SRV`: replacement sales number / value.

### Step 3 — Metadata Join

Livestock metadata (`livestock_unit_coef`, `species`) are joined from
`data_extra$livestock` by `FADN_code_letter`.

### Step 4 — ALU and Qobs Calculation

- `ALU` (Average Livestock Units): retained from the input if available,
  otherwise computed as `AN × livestock_unit_coef`.

- `Qobs` (Observed number of animals, head): estimated as the row-wise
  mean of `AN`, `ALU / livestock_unit_coef`, `ON`, and `CN`, ignoring
  `NA` values. This averaging strategy maximises data coverage across
  FADN datasets that report different subsets of these variables.

Records with `Qobs == 0` are removed.

### Step 5 — Sales Variable Imputation

Missing sales variables are imputed using the following fallback rules:

- `SSN`: imputed from `SN` if missing (all sales assumed to be for
  slaughter).

- `SSV`: imputed from `SV` if missing.

- `SRN`, `SRV`: set to `0` if missing (no replacement sales assumed).

Columns are created with `NA` if absent from the input to avoid errors
in [`coalesce`](https://dplyr.tidyverse.org/reference/coalesce.html).

## Note

Input livestock variables must be expressed in the units described in
the FADN data dictionary (either livestock units or number of animals).
A message listing all recognised livestock codes is printed at runtime.

## See also

[`.parse_farm_data`](https://sarah-huet.github.io/FADN2Footprint/reference/dot-parse_farm_data.md),
[`.parse_crop_data`](https://sarah-huet.github.io/FADN2Footprint/reference/dot-parse_crop_data.md),
[`data_4FADN2Footprint`](https://sarah-huet.github.io/FADN2Footprint/reference/data_4FADN2Footprint.md),
[`data_extra`](https://sarah-huet.github.io/FADN2Footprint/reference/data_extra.md)
