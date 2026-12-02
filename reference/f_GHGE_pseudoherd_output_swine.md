# Calculate GHG emission intensity of swine pseudoherd outputs (meat)

f_GHGE_pseudoherd_output_swine allocates the greenhouse gas emissions of
the swine pseudoherd (on-farm and estimated off-farm animals) to their
respective co-products (meat, living animals) using economic allocation,
and computes emission intensities per hectare (farm and pseudofarm) and
per tonne of product.

## Usage

``` r
f_GHGE_pseudoherd_output_swine(object, overwrite = FALSE, ...)
```

## Arguments

- object:

  An S4 object of class "FADN2Footprint" prepared by the package
  workflow, providing `object@traceability$id_cols`, `object@farm` (for
  NUTS2), and `object@output` (living_animals, meat).

- overwrite:

  Logical. If TRUE, forces recomputation of intermediate results
  (f_pseudoherd_animals, f_GHGE_pseudoherd,
  f_pseudoherd_output_off_farm) rather than reusing previously
  cached/stored values. Default is FALSE.

- ...:

  Additional arguments passed to f_pseudoherd_animals and
  f_GHGE_pseudoherd.

## Value

A tibble with one row per farm × output (meat, etc.) for swine,
containing:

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

- **Meat**: the meat activity produces two co-products — living animals
  and meat. All pseudoherd animals are involved in the meat activity.
  The economic allocation ratio (econ_alloc_meat) is computed from both
  on-farm sales (`object@output$living_animals`, `object@output$meat`)
  and estimated off-farm production (from f_pseudoherd_output_off_farm).

**2. Calculate emission intensity:** Meat production volume combines
on-farm production (`object@output$meat`) with estimated off-farm
production (`f_pseudoherd_output_off_farm`\$pseudoherd_output_meat),
summed per farm and output. These production volumes are joined (on
id_cols and output) to the allocated pseudoherd emissions, and emission
intensities are computed for all pseudoherd GHG-related columns
(matching "kgCO2e" and "pseudoherd"):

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
ghge_pseudoherd_output_swine <- f_GHGE_pseudoherd_output_swine(f)
head(ghge_pseudoherd_output_swine)
} # }
```
