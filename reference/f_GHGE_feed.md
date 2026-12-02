# Estimate GHG Emissions from Livestock Feed (On-Farm and Off-Farm)

Calculates the greenhouse gas (GHG) emissions associated with feed
consumption by livestock, covering both on-farm produced and purchased
(off-farm) feed. Results are returned from cache if already computed for
the provided `FADN2Footprint` object.

The function follows a four-step approach:

1.  **Feed estimation**: on-farm and off-farm feed intake is retrieved
    from
    [`infer_practices`](https://sarah-huet.github.io/FADN2Footprint/reference/infer_practices.md),
    providing feed quantities per livestock category and feed type.

2.  **On-farm feed impact**: GHG emissions from on-farm produced crops
    used as feed are retrieved from
    [`f_GHGE_crops`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_crops.md)
    and matched to feed flows; crop area allocated to feed is
    back-calculated from dry matter intake and crop yield.

3.  **Off-farm feed impact**: GHG emissions for purchased feed are
    estimated by matching feed categories (Sailley typology) to average
    crop-level GHG intensities, computed from observed on-farm practices
    at COUNTRY × farming system × organic status level, with a
    hierarchical fallback to broader averages when local data are
    insufficient. Soybean meal is treated separately using literature
    values (see below).

4.  **Aggregation**: on-farm and off-farm feed impacts are combined into
    a single herd-level feed impact table.

## Usage

``` r
f_GHGE_feed(object, overwrite = FALSE, ...)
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

- ...:

  Additional arguments.

## Value

A named `list` with two elements:

- herd_feed:

  [`tibble`](https://tibble.tidyverse.org/reference/tibble.html).
  Detailed feed ration per livestock category and feed type, as produced
  by
  [`infer_practices`](https://sarah-huet.github.io/FADN2Footprint/reference/infer_practices.md),
  enriched with farm characteristics (COUNTRY, organic status, UAA).

- herd_feed_impact:

  [`tibble`](https://tibble.tidyverse.org/reference/tibble.html). Feed
  ration with associated GHG impact estimates. One row per farm ×
  livestock category × feed item combination, with the following key
  columns:

  ...

  :   Traceability identifier columns (`object@traceability$id_cols`).

  FADN_code_letter

  :   `character`. FADN livestock category code.

  FADN_code_feed

  :   `character`. FADN crop code of the feed ingredient (on-farm feed
      only).

  Sailley_feed

  :   `character`. Sailley feed ingredient category.

  feed_origin

  :   `character`. `"feed_produced"` for on-farm feed or
      `"feed_purchased"` for purchased feed.

  DM_t_livcat

  :   `numeric`. Dry matter quantity of the feed ingredient allocated to
      the livestock category (t DM yr\\^{-1}\\).

  yield

  :   `numeric`. Crop yield used to back-calculate feed area (t DM
      ha\\^{-1}\\).

  area_ha_livcat

  :   `numeric`. Area allocated to feed production (ha).

  ...\_kgCO2e

  :   `numeric`. GHG emission components from
      [`f_GHGE_crops`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_crops.md)
      (kg CO2-eq yr\\^{-1}\\), including `total_ghg_crop_kgCO2e`,
      `N2O_d_kgCO2e`, `N2O_ATD_kgCO2e`, `N2O_L_kgCO2e`,
      `ghg_ferti_prod_kgCO2e`, `ghg_diesel_crop_kgCO2e`,
      `ghg_elec_crop_kgCO2e`.

  total_ghg_crop_kgCO2e_per_t

  :   `numeric`. GHG intensity per tonne of dry matter (kg CO2-eq
      t\\^{-1}\\ DM).

  total_ghg_crop_kgCO2e_per_ha

  :   `numeric`. GHG intensity per hectare (kg CO2-eq ha\\^{-1}\\).

## Details

### On-Farm Feed Impact

For feed produced on the farm, GHG emissions per tonne and per hectare
are taken directly from
[`f_GHGE_crops`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_crops.md).
The area allocated to feed production is estimated as:
\$\$area\\ha\_{feed} = \frac{DM\\t\\crop}{yield}\$\$ where
\\DM\\t\\crop\\ is the dry matter tonnage of the crop allocated to the
feed ration and \\yield\\ is the observed on-farm crop yield (t DM
ha\\^{-1}\\).

### Off-Farm Feed Impact

Purchased feed GHG intensities are estimated via a two-level spatial
averaging procedure using
[`h_average_practices`](https://sarah-huet.github.io/FADN2Footprint/reference/h_average_practices.md):

- **Primary grouping**: FADN livestock category × Sailley feed category
  × survey year × COUNTRY region × organic status, weighted by utilised
  agricultural area (`SYS02`).

- **Secondary fallback**: FADN livestock category × Sailley feed
  category × organic status (cross-year, cross-region mean), used when
  primary-level averages are unavailable (e.g., farms that purchase all
  their feed and record no crop data).

Feed categories follow the Sailley et al. (2021) feed flow typology
([`data_extra`](https://sarah-huet.github.io/FADN2Footprint/reference/data_extra.md)`$Sailley_2021_feed_flows`),
which maps FADN crop codes to aggregated feed ingredient classes.

### Soybean Meal

Soybean meal (`Sailley_feed == "Dont_tourteau_de_soja"`) is treated
separately because it is predominantly imported from Latin America
(Overmars et al., 2015). Fixed literature values are applied:

- Yield: 2.45 t ha\\^{-1}\\ (Latin American average, Overmars et al.,
  2015)

- GHG intensity: 0.85 kg CO2-eq kg\\^{-1}\\ soybean meal, excluding
  land-use change and deforestation (Ecoalim v9)

- Derived: \\total\\ghg\\crop\\kgCO2e\\per\\ha\\ = \\0.85 \times 10^3
  \times 2.45\\

## Note

- The cache key used is `object@footprints$BVIAS$BVI_feed`; if non-null,
  the cached result is returned immediately without recomputation.

- Additional arguments passed via `...` are currently reserved for
  future use (e.g., alternative emission factor sources or deforestation
  adjustments for soybean).

- GHG emissions from soybean meal currently exclude land-use change
  (deforestation) contributions; inclusion is planned in a future
  release.

## References

Overmars, K.P., Gerber, P., Leip, A., Lesschen, J.P., Witzke, H.P. and
Verburg, P.H. (2015). Linking land use to food supply chains to assess
the environmental footprint of EU diets. *Global Environmental Change*,
35, 335–346.
[doi:10.1016/j.gloenvcha.2015.09.007](https://doi.org/10.1016/j.gloenvcha.2015.09.007)

Sailley, S.F. et al. (2021). Feed use in European livestock systems: A
review and application to national feed balance sheets. *Animal Feed
Science and Technology*, 272, 114782.
[doi:10.1016/j.anifeedsci.2020.114782](https://doi.org/10.1016/j.anifeedsci.2020.114782)

Ecoalim (v9). LCA database for animal feed ingredients. INRAE, France.
<https://ecoalim.inrae.fr>

## See also

[`f_GHGE_crops`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_crops.md),
[`infer_practices`](https://sarah-huet.github.io/FADN2Footprint/reference/infer_practices.md),
[`f_feed_onfarm`](https://sarah-huet.github.io/FADN2Footprint/reference/f_feed_onfarm.md),
[`f_feed_offfarm`](https://sarah-huet.github.io/FADN2Footprint/reference/f_feed_offfarm.md),
[`h_average_practices`](https://sarah-huet.github.io/FADN2Footprint/reference/h_average_practices.md),
[`FADN2Footprint`](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-class.md)
