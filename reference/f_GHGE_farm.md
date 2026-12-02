# Compute farm-scale greenhouse gas emissions (GHGE)

f_GHGE_farm aggregates greenhouse gas emissions at the farm level by
combining crop and livestock footprints computed by the package. It
produces per‑farm totals for CO2, N2O, CH4 and aggregated CO2‑eq
indicators both for the observed farm system (Scope 1&2; "farm") and for
the pseudo‑farm that includes emissions embodied in purchased feed and N
fertilizer production (Scope 1&2&3; "pseudofarm").

## Usage

``` r
f_GHGE_farm(object, overwrite = FALSE, account_pseudoherd = F, ...)
```

## Arguments

- object:

  An S4 object of class "FADN2Footprint". Required slots used by the
  function include at least:

  - `object@traceability$id_cols` (character vector of id columns used
    for joins),

  - `object@farm` (farm metadata table),

  - underlying helpers
    [`f_GHGE_crops()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_crops.md)
    and
    [`f_GHGE_herd()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_herd.md)
    must be available and compatible with the package naming conventions
    for emission columns.

- overwrite:

  Logical (default FALSE). If FALSE and cached results exist, the
  function returns the cached object and no recomputation is performed.
  If TRUE, existing cached GHGE results are ignored and computations are
  re-run.

- account_pseudoherd:

  `logical`. If `TRUE`, off-farm pseudo-herd outputs estimated from
  purchased feed are included alongside on-farm herd outputs in the
  economic allocation step. Defaults to `FALSE`.

- ...:

  Additional arguments passed to internal helper functions.

## Value

A tibble with one row per farm (identified by
`object@traceability$id_cols`) and columns for each emission component
and aggregate indicator (all in kg CO2-equivalent), including:

- crop:

  Per-farm summed crop emission components (prefix crop\_).

- herd\_:

  Per-farm summed herd emission components (prefix herd\_).

- herd_purchased_feed_ghge_kgCO2e:

  Scope 3 purchased feed emissions.

- farm_total_ghge_kgCO2e:

  Total scope 1 & 2 farm GHGE.

- pseudofarm_total_ghge_kgCO2e:

  Total scope 1, 2 & 3 GHGE.

- farm_total_CO2_kgCO2e:

  Total CO2 scope 1 & 2.

- pseudofarm_total_CO2_kgCO2e:

  Total CO2 scope 1, 2 & 3.

- farm_total_N2O_kgCO2e:

  Total N2O from soils and manure.

- farm_total_CH4_kgCO2e:

  Total CH4 from enteric fermentation and manure management.

## Details

The function proceeds in three steps:

Step 1 – Crop GHGE (f_GHGE_crops): Per-crop emission components are
summed across all crops on the farm, including:

- direct and indirect soil N2O (crop_N2O_d, crop_N2O_ATD, crop_N2O_L),

- diesel combustion (crop_ghg_diesel_crop),

- electricity consumption (crop_ghg_elec_crop),

- upstream N fertiliser production (crop_ghg_ferti_prod; scope 3).
  Intensity metrics (per_ha, per_t columns) are excluded from the
  farm-level summation.

Step 2 – Herd and purchased feed GHGE (f_GHGE_herd): Per-animal-category
emission components are summed across the herd, including:

- enteric CH4 fermentation (herd_CH4_enteric),

- manure management CH4 (herd_CH4_MM),

- manure management direct N2O (herd_N2O_D_MM),

- manure management indirect N2O via grazing (herd_N2O_G_mm) and
  leaching/runoff (herd_N2O_L_mm). Intensity metrics (per_ha, per_t,
  per_anim columns) are excluded. Purchased feed GHGE is derived as the
  difference between pseudo-farm (all feed including purchased) and
  on-farm-only feed emissions (herd_purchased_feed_ghge_kgCO2e; scope
  3).

Step 3 – Farm-scale aggregation: Crop and herd summaries are joined to
the farm table and the following aggregate indicators are computed:

- farm_total_ghge_kgCO2e: total scope 1 & 2 emissions (on-farm crops +
  livestock; note that on-farm feed is already counted in the crop
  footprint and is not double-counted).

- pseudofarm_total_ghge_kgCO2e: total scope 1, 2 & 3 emissions, adding
  upstream fertiliser production and purchased feed emissions.

- farm_total_CO2_kgCO2e: scope 1 & 2 CO2 from diesel and electricity.

- pseudofarm_total_CO2_kgCO2e: adds scope 3 CO2 from fertiliser
  production.

- farm_total_N2O_kgCO2e: total N2O from managed soils and manure
  management.

- farm_total_CH4_kgCO2e: total CH4 from enteric fermentation and manure
  management.

All NA values in emission components are treated as zero before
summation.

The function returns cached results stored in
`object@footprints$GHGE$GHGE_farm` when present and overwrite = FALSE.

## See also

f_GHGE_crops(), f_GHGE_herd(), f_GHGE_herd_output(),
compute_footprint_ghg()

## Examples

``` r
if (FALSE) { # \dontrun{
# f is a prepared FADN2Footprint object
farm_ghge <- f_GHGE_farm(f)
head(farm_ghge)

# Include pseudo-herd animals
farm_ghge2 <- f_GHGE_farm(f, account_pseudoherd = TRUE)

# Force recomputation
farm_ghge3 <- f_GHGE_farm(f, overwrite = TRUE)
} # }
```
