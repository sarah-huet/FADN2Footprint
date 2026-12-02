# Calculate GHG emission intensity of poultry pseudoherd outputs (eggs and meat)

f_GHGE_pseudoherd_output_poultry allocates the greenhouse gas emissions
of the poultry pseudoherd (on-farm and estimated off-farm animals) to
their respective co-products (eggs, meat, living animals) using economic
allocation, and computes emission intensities per hectare (farm and
pseudofarm) and per tonne of product.

## Usage

``` r
f_GHGE_pseudoherd_output_poultry(object, overwrite = FALSE, ...)
```

## Arguments

- object:

  An S4 object of class "FADN2Footprint" prepared by the package
  workflow, providing `object@traceability$id_cols`, `object@farm` (for
  NUTS2), and `object@output` (living_animals, meat,
  other_herd_products).

- overwrite:

  Logical. If TRUE, forces recomputation of intermediate results
  (f_pseudoherd_animals, f_GHGE_pseudoherd,
  f_pseudoherd_output_off_farm) rather than reusing previously
  cached/stored values. Default is FALSE.

- ...:

  Additional arguments passed to f_pseudoherd_animals and
  f_GHGE_pseudoherd.

## Value

A tibble with one row per farm × output (eggs, chicken meat, etc.) for
poultry, containing:

- Allocated GHG emissions:

  Pseudoherd-related columns matching "kgCO2e" and "pseudoherd",
  allocated to each co-product via economic allocation.

- prod_t:

  Production volume (tonnes) of the corresponding output, combining
  on-farm and (for meat) estimated off-farm production.

- Emission intensities:

  Additional columns suffixed "\_per_ha_farm", "\_per_ha_pseudofarm" and
  "\_per_t", expressing emissions per hectare (farm or pseudofarm feed
  area) and per tonne of product.

## Details

The function proceeds in two main steps:

**1. Allocate activity emissions to co-products:**

- **Eggs**: the eggs activity produces one product. The share of
  pseudoherd animals involved in the eggs activity is derived from
  f_pseudoherd_animals (share_eggs_act_Qeq = Qeq_eggs / Qeq) and used to
  weight the total pseudoherd emissions (from f_GHGE_pseudoherd, joined
  on id_cols and FADN_code_letter). Because off-farm animals are
  considered negligible for this activity, there are no off-farm animals
  nor production; as there is only one product, all pseudoherd emissions
  of this activity are attributed to eggs.

- **Meat**: the meat activity produces on product — chicken meat. The
  share of pseudoherd animals involved in the meat activity
  (share_meat_act_Qeq = Qeq_meat / Qeq) is used to weight pseudoherd
  emissions. Because off-farm animals are considered negligible for this
  activity, there are no off-farm animals nor production; as there is
  only one product, all pseudoherd emissions of this activity are
  attributed to chicken meat.

**2. Calculate emission intensity:** Eggs production volume (prod_t) is
retrieved from on-farm data only (`object@output$other_herd_products`),
since there is no off-farm eggs production. Meat production volume
combines on-farm production (`object@output$meat`) with estimated
off-farm production
(`f_pseudoherd_output_off_farm`\$pseudoherd_output_meat), summed per
farm and output. These production volumes are joined (on id_cols and
output) to the allocated pseudoherd emissions, and emission intensities
are computed for all pseudoherd GHG-related columns (matching "kgCO2e"
and "pseudoherd"):

- per hectare of on-farm feed area (excluding pseudofarm-related
  columns), suffixed "\_per_ha_farm";

- per hectare of pseudofarm feed area (excluding farm-related columns),
  suffixed "\_per_ha_pseudofarm";

- per tonne of product (prod_t), suffixed "\_per_t".

## See also

f_GHGE_pseudoherd, f_pseudoherd_animals, f_pseudoherd_output_off_farm,
f_GHGE_pseudoherd_output_swine, f_GHGE_pseudoherd_output_poultry

## Examples

``` r
if (FALSE) { # \dontrun{
# f is a prepared FADN2Footprint object
ghge_pseudoherd_output_poultry <- f_GHGE_pseudoherd_output_poultry(f)
head(ghge_pseudoherd_output_poultry)
} # }
```
