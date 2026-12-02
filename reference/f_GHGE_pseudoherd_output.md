# Estimate Greenhouse Gas Emissions for Pseudoherd Outputs

Computes greenhouse gas emissions (GHG, kg CO\\\_2\\e) allocated to
livestock outputs (milk, meat, eggs) for each farm x year x livestock
category combination, accounting for both on-farm animals and the
off-farm animals implied by purchased feed / young stock (the
"pseudoherd"). Mirrors
[`f_GHGE_herd_output`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_herd_output.md),
but carries three parallel boundaries throughout the allocation chain:
`on_farm`, `off_farm` and `pseudoherd` (on_farm + off_farm).

## Usage

``` r
f_GHGE_pseudoherd_output(
  object,
  overwrite = FALSE,
  account_pseudoherd = TRUE,
  ...
)
```

## Arguments

- object:

  A valid `FADN2Footprint` S4 object.

- overwrite:

  Logical (default FALSE). If FALSE and cached results exist, the cached
  object is returned.

- account_pseudoherd:

  Logical (default TRUE, unlike
  [`f_GHGE_herd_output`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_herd_output.md)).
  Passed to
  [`f_output_econ_alloc`](https://sarah-huet.github.io/FADN2Footprint/reference/f_output_econ_alloc.md)
  to include off-farm animal outputs in the economic allocation ratios.

- ...:

  Additional arguments passed to internal helper functions.

## Value

A named `list` with three elements (`GHGE_milk`, `GHGE_meat`,
`GHGE_eggs`), each a
[`tibble`](https://tibble.tidyverse.org/reference/tibble.html) with one
row per farm x year x activity x output x species x boundary, where
`boundary` distinguishes `"on_farm"`, `"off_farm"` and `"pseudoherd"`
impacts.

## Details

### Step 1 - Pseudoherd activities and outputs

Off-farm animals are distributed across activities (milk / meat / eggs)
using
[`f_pseudoherd_animals`](https://sarah-huet.github.io/FADN2Footprint/reference/f_pseudoherd_animals.md),
which already reports, per farm x year x livestock category: `Qobs`
(on-farm heads), `Qeq` (pseudoherd heads, on-farm + off-farm) and
`Qofffarm` (off-farm heads), together with their activity-level splits
(`Qobs_milk`, `Qobs_meat`, `Qeq_milk`, `Qeq_meat`). Head counts are
converted to livestock units (LU) using
`data_extra$livestock$livestock_unit_coef`, and summed per farm x
activity x boundary.

### Step 2 - Herd, electricity and fuel impacts

Direct herd emissions (enteric fermentation, manure management) and feed
emissions are retrieved from
[`f_GHGE_pseudoherd`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_pseudoherd.md),
which itself distinguishes on-farm and off-farm animals impacts (columns
suffixed `_livcat`, `_livcat_offfarm` and `_livcat_pseudoherd`).
Electricity
([`f_GHGE_elec`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_elec.md))
and fuel
([`f_GHGE_fuels`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_fuels.md))
impacts are also computed but not yet merged (as in
[`f_GHGE_herd_output`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_herd_output.md)),
since no off-farm analog currently exists for on-site energy use.

### Step 3 - Allocation of impacts to activities

For each boundary, impacts are prorated across activities using the LU
share of that boundary's animals in that activity:
`Qobs_activity_LU / Qobs_LU` for `on_farm`,
`Qofffarm_activity_LU / Qofffarm_LU` for `off_farm`, and
`Qeq_activity_LU / Qeq_LU` for `pseudoherd`.

### Step 4 - Allocation of activity impacts to outputs

Economic allocation ratios are retrieved via
[`f_output_econ_alloc`](https://sarah-huet.github.io/FADN2Footprint/reference/f_output_econ_alloc.md)
(optionally including pseudo-herd outputs when
`account_pseudoherd = TRUE`), and applied to each boundary's
activity-level impact.

### Step 5 - Aggregation per output

`meat_cull_cow` is recoded as `meat_beef`. CO2e, area and production
variables are summed per farm x year x activity x output x species x
boundary, and expressed per hectare (farm / pseudo-farm feed area) and
per tonne of product.

### Step 6 - Per product type tables

Results are split into `GHGE_milk` (`output == "milk"`), `GHGE_meat`
(`activity == "meat"`) and `GHGE_eggs` (`activity == "eggs"`), each
carrying the `boundary` column (`on_farm`, `off_farm`, `pseudoherd`).

## See also

[`f_GHGE_herd_output`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_herd_output.md),
[`f_GHGE_pseudoherd`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_pseudoherd.md),
[`f_pseudoherd_animals`](https://sarah-huet.github.io/FADN2Footprint/reference/f_pseudoherd_animals.md),
[`f_herd_activities`](https://sarah-huet.github.io/FADN2Footprint/reference/f_herd_activities.md),
[`f_output_econ_alloc`](https://sarah-huet.github.io/FADN2Footprint/reference/f_output_econ_alloc.md),
[`data_4FADN2Footprint`](https://sarah-huet.github.io/FADN2Footprint/reference/data_4FADN2Footprint.md)
