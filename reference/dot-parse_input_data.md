# Parse and Structure Farm Input Data from Harmonised FADN Input

An internal function that extracts, cleans, and enriches farm-level
input variables (purchased feeds, fertilisers, pesticides, fuels, and
electricity) from a harmonised FADN data frame. Fuel quantities are
estimated from expenditure values and country- or EU-level fuel prices
where direct quantity records are unavailable.

## Usage

``` r
.parse_input_data(df_harmonized, id_cols)
```

## Arguments

- df_harmonized:

  A [`tibble`](https://tibble.tidyverse.org/reference/tibble.html) or
  [`data.frame`](https://rdrr.io/r/base/data.frame.html) containing
  harmonised FADN variables in wide format. Must include at minimum the
  columns specified in `id_cols`, `COUNTRY`, `YEAR`, and the core input
  expenditure variables listed above.

- id_cols:

  A `character` vector of column names used as farm × year identifiers
  (e.g., `c("FADN_ID", "YEAR")`).

## Value

A [`tibble`](https://tibble.tidyverse.org/reference/tibble.html) with
one row per farm × year, containing:

- ...:

  Traceability identifier columns (`id_cols`).

- feed_purch_concent_graz:

  `numeric`. Purchased concentrate feed expenditure for grazing
  livestock (EUR yr\\^{-1}\\).

- feed_purch_rough_graz:

  `numeric`. Purchased roughage expenditure for grazing livestock (EUR
  yr\\^{-1}\\).

- feed_purch_concent_pigs:

  `numeric`. Purchased concentrate feed expenditure for pigs (EUR
  yr\\^{-1}\\).

- feed_purch_concent_poultry:

  `numeric`. Purchased concentrate feed expenditure for poultry (EUR
  yr\\^{-1}\\).

- sales_contract_cattle, sales_contract_sheepgoat, sales_contract_pigs,
  sales_contract_poultry:

  `numeric`, optional. Sales values of animals reared under contract
  (EUR yr\\^{-1}\\), present only when the corresponding `PCNTR*_SV`
  variables exist in the input data.

- N_min_ferti_Q:

  `numeric`. Mineral nitrogen fertiliser quantity (kg N yr\\^{-1}\\).

- pesticides_v:

  `numeric`. Pesticide expenditure (EUR yr\\^{-1}\\).

- diesel_v, heating_fuels_v, elec_V:

  `numeric`. Energy expenditure for motor fuel, heating fuel, and
  electricity (EUR yr\\^{-1}\\).

- diesel_l:

  `numeric`. Motor fuel consumption (L yr\\^{-1}\\), observed or imputed
  from expenditure and fuel price.

- heating_fuels_l:

  `numeric`. Heating fuel consumption (L yr\\^{-1}\\), observed or
  imputed.

- diesel_MJ:

  `numeric`. Motor fuel consumption in energy terms (MJ yr\\^{-1}\\),
  computed as `diesel_l × 37.9`.

- heating_fuels_MJ:

  `numeric`. Heating fuel consumption in energy terms (MJ yr\\^{-1}\\),
  computed as `heating_fuels_l × 37.9`.

## Details

### Step 1 — Variable Selection and Renaming

Core FADN input variables are selected and renamed to human-readable
names:

- **Purchased feeds** (EUR): concentrates and roughages for grazing
  livestock (`IGRFEDCNCTRPUR_V`, `IGRFEDCRSPUR_V`), concentrates for
  pigs (`IPIGFEDPUR_V`) and poultry (`IPLTRFEDPUR_V`).

- **Mineral fertiliser quantity**: nitrogen inputs (`INUSE_Q`, kg N).

- **Pesticides expenditure** (`IPROT_V`, EUR).

- **Energy expenditure**: motor fuel (`IFULS_V`), heating fuel
  (`IHFULS_V`), and electricity (`IELE_V`) in EUR.

- **Fuel quantities** (litres, optional): `IFULS_Q` and `IHFULS_Q` are
  included where available, otherwise set to `NA`.

- **Contract rearing sales** (EUR, optional): sales values of animals
  reared under contract (`PCNTRCATL_SV`, `PCNTRSHEPGOAT_SV`,
  `PCNTRPIG_SV`, `PCNTRPLTR_SV`), included where available as
  `sales_contract_*` columns. They are used for contract-animal feed
  imputation to purchased feed supplied by the integrator.

### Step 2 — Zero-Row Filtering

Rows where all numeric non-identifier variables are zero or `NA` are
removed before the fuel price join to reduce memory usage.

### Step 3 — Fuel Price Preparation

Country- and year-specific fuel prices are sourced from `ref_fuel_wob`:

- `PFUEL_ROAD`: price of road/motor fuel (EUR L\\^{-1}\\).

- `PFUEL_HEAT`: price of heating fuel (EUR L\\^{-1}\\).

EU-27 average prices (mean across all countries by year) are computed as
a fallback for country × year combinations with missing price data.

### Step 4 — Quantity Imputation and Energy Conversion

- **Fuel prices**: country-specific price is used where available; EU-27
  average price is used as fallback via
  [`coalesce`](https://dplyr.tidyverse.org/reference/coalesce.html).

- **Fuel quantities** (litres): observed `IFULS_Q` / `IHFULS_Q` are used
  where available; otherwise estimated as expenditure divided by the
  resolved fuel price (`diesel_v / final_price_road`).

- **Energy content conversion**: fuel quantities are converted to
  megajoules using a fixed factor of 37.9 MJ L\\^{-1}\\ (appropriate for
  diesel and light heating fuel).

Intermediate price columns (`PFUEL_*`, `final_price_*`) are dropped from
the output. Nitrogen GAM predictions are restricted to positive
fertiliser expenditure before 2017. By maintainer instruction
(2026-11-06), TF14 46 and 47 use the TF14 45 coefficients for prediction
only; recorded farm classifications are preserved. This grouping is an
explicit assumption, not a refitted model. Other unsupported factor
levels raise an error.

## References

World Oil & Biofuels (WOB) database. Fuel price series used for quantity
imputation, accessed via `ref_fuel_wob`.

## See also

[`.parse_farm_data`](https://sarah-huet.github.io/FADN2Footprint/reference/dot-parse_farm_data.md),
[`.parse_crop_data`](https://sarah-huet.github.io/FADN2Footprint/reference/dot-parse_crop_data.md),
[`.parse_herd_data`](https://sarah-huet.github.io/FADN2Footprint/reference/dot-parse_herd_data.md),
[`data_4FADN2Footprint`](https://sarah-huet.github.io/FADN2Footprint/reference/data_4FADN2Footprint.md),
[`data_extra`](https://sarah-huet.github.io/FADN2Footprint/reference/data_extra.md)
