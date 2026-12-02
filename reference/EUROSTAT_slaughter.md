# Eurostat slaughter allocation reference data

Country-, year-, and livestock-category-specific reference shares used
to estimate slaughter flows for FADN livestock categories.

## Usage

``` r
data(EUROSTAT_slaughter)
```

## Format

A tibble with columns `FADN_code_letter`, `Country_ISO_3166_1_A3`,
`YEAR`, `eurostat_meat`, `share_SSN`, and `share_SRN`.
