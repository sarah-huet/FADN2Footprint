# Calculate GHG emission intensity of cattle outputs (milk and meat)

f_GHGE_herd_output_cattle allocates the greenhouse gas emissions of
cattle herd activities to their respective co-products (milk, cull cow
meat, veal/beef meat, living animals) using economic allocation, and
computes emission intensities per hectare (farm and pseudofarm) and per
tonne of product.

## Usage

``` r
f_GHGE_herd_output_cattle(object, overwrite = FALSE, ...)
```

## Arguments

- object:

  An S4 object of class "FADN2Footprint" prepared by the package
  workflow, providing `object@traceability$id_cols` and object@output
  (living_animals, meat, other_herd_products).

- overwrite:

  Logical. If TRUE, forces recomputation of intermediate results
  (f_herd_activities and f_GHGE_herd) rather than reusing previously
  cached/stored values. Default is FALSE.

- ...:

  Additional arguments passed to f_herd_activities and f_GHGE_herd.

## Value

A tibble with one row per farm × output (milk, meat_cull_cow, veal/beef
meat, etc.) for cattle, containing:

- Allocated GHG emissions:

  Columns matching "kgCO2e" and "area_ha", allocated to each co-product
  via economic allocation.

- prod_t:

  Production volume (tonnes) of the corresponding output.

- Emission intensities:

  Additional columns suffixed "\_per_ha_farm", "\_per_ha_pseudofarm" and
  "\_per_t", expressing emissions per hectare (farm or pseudofarm feed
  area) and per tonne of product.

## Details

The function proceeds in two main steps:

**1. Allocate activity emissions to co-products:**

- **Milk**: the milk activity produces two co-products — milk and cull
  cow meat. The number of animals involved in the milk activity is
  derived from f_herd_activities (share_milk_act = Qobs_milk / Qobs),
  and used to weight the total herd emissions (from f_GHGE_herd). An
  economic allocation ratio (econ_alloc_milk) is computed from sales
  values of milk and cull cow meat (`object@output$other_herd_products`
  and `object@output$meat`), and applied to split the milk activity's
  emissions between the two co-products.

- **Meat**: the meat activity produces three co-products — living
  animals, veal meat and beef meat. Similarly, the share of animals
  involved in the meat activity (share_meat_act = Qobs_meat / Qobs) is
  used to weight herd emissions, and an economic allocation ratio
  (econ_alloc_meat) computed from `object@output$living_animals` and
  `object@output$meat` is applied. The cull cow meat emissions from the
  milk activity are subsequently added to the meat co-product emissions.

**2. Calculate emission intensity:** Milk and meat production volumes
(prod_t) are retrieved from `object@output$other_herd_products` and
`object@output$meat` respectively, and joined to the allocated
emissions. Emission intensities are then computed for all GHG-related
columns (matching "kgCO2e"):

- per hectare of on-farm feed area (excluding pseudofarm-related
  columns), suffixed "\_per_ha_farm";

- per hectare of pseudofarm feed area (excluding farm-related columns),
  suffixed "\_per_ha_pseudofarm";

- per tonne of product (prod_t), suffixed "\_per_t".

## See also

f_GHGE_herd, f_herd_activities, f_GHGE_herd_output_swine,
f_GHGE_herd_output_poultry

## Examples

``` r
if (FALSE) { # \dontrun{
# f is a prepared FADN2Footprint object
ghge_output_cattle <- f_GHGE_herd_output_cattle(f)
head(ghge_output_cattle)
} # }
```
