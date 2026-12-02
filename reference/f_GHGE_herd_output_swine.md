# Calculate GHG emission intensity of swine outputs (meat)

f_GHGE_herd_output_swine allocates the greenhouse gas emissions of swine
herd activities to their respective co-products (pork meat, living
animals) using economic allocation, and computes emission intensities
per hectare (farm and pseudofarm) and per tonne of product.

## Usage

``` r
f_GHGE_herd_output_swine(object, overwrite = FALSE, ...)
```

## Arguments

- object:

  An S4 object of class "FADN2Footprint" prepared by the package
  workflow, providing `object@traceability$id_cols` and `object@output`
  (living_animals, meat).

- overwrite:

  Logical. If TRUE, forces recomputation of intermediate results
  (f_herd_activities and f_GHGE_herd) rather than reusing previously
  cached/stored values. Default is FALSE.

- ...:

  Additional arguments passed to f_herd_activities and f_GHGE_herd.

## Value

A tibble with one row per farm × output (meat) for swine, containing:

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

- **Meat**: the meat activity produces two co-products — living animals,
  and pork meat. As all animals are involved in the meat activity, all
  swine herd emissions are summed, and an economic allocation ratio
  (econ_alloc_meat) computed from `object@output$living_animals` and
  `object@output$meat` is applied.

**2. Calculate emission intensity:** Meat production volumes (prod_t)
are retrieved from `object@output$meat`, and joined to the allocated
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
ghge_output_swine <- f_GHGE_herd_output_swine(f)
head(ghge_output_swine)
} # }
```
