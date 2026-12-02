# Calculate GHG emission intensity of cattle pseudoherd outputs (milk and meat)

f_GHGE_pseudoherd_output_cattle allocates the greenhouse gas emissions
of the cattle pseudoherd (on-farm and estimated off-farm animals) to
their respective co-products (milk, cull cow meat, veal/beef meat,
living animals) using economic allocation, and computes emission
intensities per hectare (farm and pseudofarm) and per tonne of product.

## Usage

``` r
f_GHGE_pseudoherd_output_cattle(object, overwrite = FALSE, ...)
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

A tibble with one row per farm × output (milk, meat_cull_cow, veal/beef
meat, etc.) for cattle, containing:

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

- **Milk**: the milk activity produces two co-products — milk and cull
  cow meat. The share of pseudoherd animals involved in the milk
  activity is derived from f_pseudoherd_animals (share_milk_act_Qeq =
  Qeq_milk / Qeq) and used to weight the total pseudoherd emissions
  (from f_GHGE_pseudoherd, joined on id_cols and FADN_code_letter).
  Because off-farm animals are estimated from the renewal of dairy cows,
  there are no off-farm dairy cows and therefore no off-farm milk or
  cull cow meat production; the economic allocation ratio
  (econ_alloc_milk) between milk and cull cow meat is thus computed
  solely from on-farm sales values (`object@output$meat` filtered on
  "meat_cull_cow" and `object@output$other_herd_products` filtered on
  "milk"), and applied (joined on id_cols) to split the milk activity's
  pseudoherd emissions between the two co-products.

- **Meat**: the meat activity produces three co-products — living
  animals, veal meat and beef meat. The share of pseudoherd animals
  involved in the meat activity (share_meat_act_Qeq = Qeq_meat / Qeq) is
  used to weight pseudoherd emissions. The economic allocation ratio
  (econ_alloc_meat) is computed from both on-farm sales
  (`object@output$living_animals`, `object@output$meat`) and estimated
  off-farm production (from f_pseudoherd_output_off_farm), after
  excluding dairy cows (FADN_code_letter == "LCOWDAIR") since their cull
  cow meat impact is already accounted for in the milk activity. The
  cull cow meat emissions from the milk activity are subsequently added
  to the meat co-product emissions.

**2. Calculate emission intensity:** Milk production volume (prod_t) is
retrieved from on-farm data only (`object@output$other_herd_products`),
since there is no off-farm milk production. Meat production volume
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
ghge_pseudoherd_output_cattle <- f_GHGE_pseudoherd_output_cattle(f)
head(ghge_pseudoherd_output_cattle)
} # }
```
