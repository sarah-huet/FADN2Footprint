# Estimate Greenhouse Gas Emissions for Crop Activities

Calculates the total greenhouse gas emissions (GHGE) associated with
crop production at the farm level, combining multiple emission sources
and expressing results both in absolute terms and per unit of land area
and product output. Results are returned from cache if already computed
for the provided `FADN2Footprint` object.

The following emission sources are aggregated:

- **Managed soils**: direct and indirect N2O emissions from synthetic
  and organic fertilizer application, crop residues, and grazing
  livestock dung and urine deposition (IPCC Equations 11.1, 2006/2019).

- **Fertilizer production**: upstream GHG emissions associated with the
  manufacturing of synthetic fertilizers.

- **Off-road diesel combustion**: farm machinery fuel use, allocated to
  each crop via economic allocation.

- **Electricity consumption**: on-farm electricity use, allocated to
  each crop via economic allocation.

## Usage

``` r
f_GHGE_crops(object, overwrite = FALSE, account_pseudoherd = FALSE, ...)
```

## Arguments

- object:

  An object of class
  [`FADN2Footprint`](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-package.md).

- overwrite:

  Logical (default FALSE). If FALSE and cached results exist, the
  function returns the cached object and no recomputation is performed.
  If TRUE, existing cached GHGE results are ignored and computations are
  re-run.

- account_pseudoherd:

  Logical, default FALSE. When TRUE, pseudo-herd animals (inferred from
  feed flows rather than directly observed) are included in the emission
  calculation. Currently reserved for future implementation.

- ...:

  Additional arguments.

## Value

A [`tibble`](https://tibble.tidyverse.org/reference/tibble.html)
containing one row per farm-crop combination, with the following
columns:

- ...:

  Traceability identifier columns as defined in
  `` `object@traceability$id_cols` `` (e.g., farm ID, year, NUTS2
  region).

- FADN_code_letter:

  `character`. FADN crop category code.

- area_ha:

  `numeric`. Harvested crop area (ha).

- prod_t:

  `numeric`. Crop production (t).

- N2O_d_kgCO2e:

  `numeric`. Direct N2O emissions from managed soils (kg CO2-eq
  yr\\^{-1}\\).

- N2O_ATD_kgCO2e:

  `numeric`. Indirect N2O emissions from atmospheric deposition (kg
  CO2-eq yr\\^{-1}\\).

- N2O_L_kgCO2e:

  `numeric`. Indirect N2O emissions from leaching and run-off (kg CO2-eq
  yr\\^{-1}\\).

- ghg_ferti_prod_kgCO2e:

  `numeric`. Upstream emissions from fertilizer production (kg CO2-eq
  yr\\^{-1}\\).

- ghg_diesel_crop_kgCO2e:

  `numeric`. Off-road diesel emissions allocated to the crop (kg CO2-eq
  yr\\^{-1}\\).

- ghg_elec_crop_kgCO2e:

  `numeric`. Electricity emissions allocated to the crop (kg CO2-eq
  yr\\^{-1}\\).

- total_ghg_crop_kgCO2e:

  `numeric`. Total GHG emissions from crop production (kg CO2-eq
  yr\\^{-1}\\).

- ...\_per_ha:

  `numeric`. Each emission column expressed per hectare (kg CO2-eq
  ha\\^{-1}\\).

- ...\_per_t:

  `numeric`. Each emission column expressed per tonne of product (kg
  CO2-eq t\\^{-1}\\).

## Details

### Economic Allocation

Fuel and electricity emissions are shared across crops proportionally to
each crop's contribution to the total farm crop output value (turnover,
`TO`): \$\$econ\\alloc_c = \frac{TO_c}{\sum_c TO_c}\$\$ where \\TO_c\\
is the economic output of crop \\c\\.

### Emission Components

All emission components (kg CO2-eq) are summed to obtain the total
crop-level GHG footprint: \$\$total\\ghg\\crop = N2O_d + N2O\_{ATD} +
N2O_L + ghg\_{ferti\\prod} + ghg\_{diesel} + ghg\_{elec}\$\$ where:

- \\N2O_d\\ = direct N2O emissions from managed soils (kg CO2-eq, from
  [`f_GHGE_n2o_msoils`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_n2o_msoils.md))

- \\N2O\_{ATD}\\ = indirect N2O emissions from atmospheric deposition
  (kg CO2-eq, from
  [`f_GHGE_n2o_msoils`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_n2o_msoils.md))

- \\N2O_L\\ = indirect N2O emissions from leaching and run-off (kg
  CO2-eq, from
  [`f_GHGE_n2o_msoils`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_n2o_msoils.md))

- \\ghg\_{ferti\\prod}\\ = upstream emissions from fertilizer production
  (kg CO2-eq, from
  [`f_GHGE_ferti_prod`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_ferti_prod.md))

- \\ghg\_{diesel}\\ = off-road diesel combustion emissions allocated to
  the crop (kg CO2-eq, from
  [`f_GHGE_fuels`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_fuels.md))

- \\ghg\_{elec}\\ = electricity consumption emissions allocated to the
  crop (kg CO2-eq, from
  [`f_GHGE_elec`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_elec.md))

### Intensity Indicators

For each emission component and for the total, emissions are
additionally expressed as:

- per hectare (kg CO2-eq ha\\^{-1}\\): dividing by `area_ha`

- per tonne of product (kg CO2-eq t\\^{-1}\\): dividing by `prod_t`

Column names follow the pattern `{emission_col}_per_ha` and
`{emission_col}_per_t`.

## Note

- If `object@footprints$GHGE$GHGE_crops` is already populated, the
  cached result is returned immediately without recomputation.

- N2O emissions from soil organic matter mineralisation following land
  use change are not yet included (TODO).

- Land use change emissions related to other farm practices (hedge
  density, ground cover, grassland management, etc.) are not yet
  included (TODO).

- `NA` values in individual emission components are treated as zero when
  computing `total_ghg_crop_kgCO2e` (via `na.rm = TRUE`).

## References

IPCC (2006). *2006 IPCC Guidelines for National Greenhouse Gas
Inventories, Volume 4: Agriculture, Forestry and Other Land Use, Chapter
11: N2O Emissions from Managed Soils, and CO2 Emissions from Lime and
Urea Application*. Eggleston H.S., Buendia L., Miwa K., Ngara T. and
Tanabe K. (eds). IGES, Japan.

IPCC (2019). *2019 Refinement to the 2006 IPCC Guidelines for National
Greenhouse Gas Inventories, Volume 4: Agriculture, Forestry and Other
Land Use, Chapter 11*. Calvo Buendia, E., Tanabe, K., Kranjc, A.,
Baasansuren, J., Fukuda, M., Ngarize, S., Osako, A., Pyrozhenko, Y.,
Shermanau, P. and Federici, S. (eds). IPCC, Switzerland.

## See also

[`f_GHGE_n2o_msoils`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_n2o_msoils.md),
[`f_GHGE_ferti_prod`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_ferti_prod.md),
[`f_GHGE_fuels`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_fuels.md),
[`f_GHGE_elec`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_elec.md),
[`f_GHGE_herd`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_herd.md),
[`FADN2Footprint`](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-class.md)
