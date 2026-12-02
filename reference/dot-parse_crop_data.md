# Parse and Structure Crop-Level Data from Harmonised FADN Input

An internal function that extracts, reshapes, and enriches crop-level
variables from a harmonised FADN data frame into a tidy long format with
one row per farm × year × crop category. The function handles:

1.  Identification and extraction of crop-specific FADN variables (area,
    production, sales) based on recognised crop codes.

2.  Enrichment with crop metadata (land use type, species) from
    [`data_extra`](https://sarah-huet.github.io/FADN2Footprint/reference/data_extra.md).

3.  Imputation of missing yields and production quantities for forage
    crops and grasslands using regional estimates based on Copernicus
    Dry Matter Production, matched by year and NUTS3 or NUTS2 region.

## Usage

``` r
.parse_crop_data(df_harmonized, farm_data, id_cols)
```

## Arguments

- df_harmonized:

  A [`tibble`](https://tibble.tidyverse.org/reference/tibble.html) or
  [`data.frame`](https://rdrr.io/r/base/data.frame.html) containing
  harmonised FADN variables in wide format, with column names following
  the convention `<FADN_code_letter>_<variable>` (e.g., `WW_TA`,
  `WW_PRQ`).

- farm_data:

  A [`tibble`](https://tibble.tidyverse.org/reference/tibble.html) or
  [`data.frame`](https://rdrr.io/r/base/data.frame.html) containing
  farm-level metadata, including at minimum the identifier columns
  (`id_cols`) and, for forage yield imputation, optionally `NUTS3`
  and/or `NUTS2` regional codes.

- id_cols:

  A `character` vector of column names to be used as farm × year
  identifiers (e.g., `c("FADN_ID", "YEAR")`).

## Value

A [`tibble`](https://tibble.tidyverse.org/reference/tibble.html) in tidy
format with one row per farm × year × crop category, containing:

- ...:

  Traceability identifier columns (`id_cols`).

- FADN_code_letter:

  `character`. FADN crop category code.

- area_ha:

  `numeric`. Utilised crop area (ha).

- prod_t:

  `numeric`. Crop production quantity (t yr\\^{-1}\\), imputed from
  Copernicus-based forage yields (t DM yr\\^{-1}\\) where available.

- sales_t:

  `numeric`. Crop sales quantity (t yr\\^{-1}\\), where available.

- yield:

  `numeric`. Crop yield (t ha\\^{-1}\\); forage yields imputed from
  Copernicus-based references are in t DM ha\\^{-1}\\ yr\\^{-1}\\.

- land_use_type:

  `character`. Land use type (`"arable"`, `"grassland"`, etc.) from
  `data_extra$crops`.

- species:

  `character`. Crop or forage species from `data_extra$crops`.

- ...:

  Additional crop-specific FADN variables present in `df_harmonized`
  (e.g., subsidies, variable costs per crop).

## Details

### Step 1 — Crop Code Identification

Valid crop codes are extracted from `data_extra$crops$FADN_code_letter`,
excluding aggregate codes ending in `_X`. Codes are sorted by decreasing
length to ensure correct regex matching when codes share a common prefix
(e.g., `WC` before `W`).

### Step 2 — Data Extraction and Reshaping

Columns matching recognised crop codes are selected from
`df_harmonized`, pivoted to long format, and then back to wide format to
obtain one row per farm × year × crop. Standard FADN variable suffixes
are renamed:

- `A or TA` → `area_ha`: utilised crop area (ha).

- `PRQ` → `prod_t`: production quantity (t).

- `SQ` → `sales_t`: sales quantity (t).

Rows with zero values are removed early to reduce memory footprint.

### Step 3 — Metadata and Basic Yield

Crop metadata (`land_use_type`, `species`) are joined from
`data_extra$crops`. A raw yield (`yield = prod_t / area_ha`) is
calculated.

### Step 4 — Reference Yields (Copernicus Dry Matter Production)

Forage reference yields are read from
`inst/ext_data/forage_yield/forage_yields_EU.xlsx`. The workbook
provides annual estimates in tonnes of dry matter per hectare for four
forage types at NUTS3 and NUTS2 levels. Matching uses the farm's NUTS3
code first and falls back to its NUTS2 code when a NUTS3 estimate is
unavailable. FADN crop codes are mapped to green maize (`CFODMZ`),
artificial grass (`CLEG`, `CFODOTH`), temporary grass (`CGRSTMP`), and
permanent grass (`CGRSXRG`, `CRG`). The estimates cover 2004–2024.

### Step 5 — Yield and Production Imputation

Missing forage yields are imputed using the Copernicus-based reference
yield for the crop type, region, and year. Missing production quantities
are then derived as \\prod_t = area\\ha \times yield\\.

## Note

- Input area variables must be in **hectares** and production variables
  in **tonnes**. A message is issued as a reminder.

- Copernicus-based reference yields are available for 2004–2024. Outside
  this period, or when no matching NUTS3/NUTS2 estimate exists, the
  parser continues to its existing FADN-average yield imputation.

- Only the listed crop codes with a corresponding workbook forage type
  receive Copernicus-based yields; other forage crops use the existing
  FADN-average fallback.

- The reference workbook is read at each call.

## References

*Regional forage yield estimates for Europe*. Copernicus Dry Matter
Production-derived dataset, included as
`inst/ext_data/forage_yield/forage_yields_EU.xlsx`; see the bundled
working paper for methodology.

## See also

[`.parse_farm_data`](https://sarah-huet.github.io/FADN2Footprint/reference/dot-parse_farm_data.md),
[`.parse_herd_data`](https://sarah-huet.github.io/FADN2Footprint/reference/dot-parse_herd_data.md),
[`data_4FADN2Footprint`](https://sarah-huet.github.io/FADN2Footprint/reference/data_4FADN2Footprint.md),
[`data_extra`](https://sarah-huet.github.io/FADN2Footprint/reference/data_extra.md)
