# Economic allocation of farm outputs

Estimates economic allocation keys at three levels of aggregation:

1.  **All outputs (farm level):** Each output's share of total farm
    sales (crops + herd), useful for allocating shared farm-level inputs
    (e.g. electricity).

2.  **Crop outputs:** Each crop output's share of total crop output
    value, useful for allocating crop-specific inputs (e.g. off-road
    diesel) across crop products. Feed crops with no market sales are
    assigned an imputed economic value (farm use value) based on total
    herd output value distributed proportionally to their dry matter use
    as feed.

3.  **Herd outputs:** Each herd output's share of total herd sales at
    the farm level and within species × activity, useful for allocating
    herd-specific inputs (e.g. heating fuel) across animal products
    (milk, meat, eggs, wool).

Economic allocation follows the life cycle assessment (LCA) approach
where environmental burdens of a multi-output process are partitioned
among co-products proportionally to their economic value.

## Usage

``` r
f_output_econ_alloc(object, account_pseudoherd = FALSE, overwrite = FALSE, ...)
```

## Arguments

- object:

  An object of class
  [`FADN2Footprint`](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-package.md).

- account_pseudoherd:

  Logical, default FALSE. When TRUE, pseudo-herd animals (inferred from
  feed flows rather than directly observed) are included in the emission
  calculation. Currently reserved for future implementation.

- overwrite:

  Logical (default FALSE). If FALSE and cached results exist, the
  function returns the cached object and no recomputation is performed.
  If TRUE, existing cached GHGE results are ignored and computations are
  re-run.

- ...:

  Additional arguments.

## Value

A named list with three data frames:

- `all_outputs`:

  Farm-level allocation across all outputs (crops + herd). Contains
  `sum_sales_e_farm` (total farm sales) and `econ_alloc_ratio_farm`
  (output sales / total farm sales).

- `crop_outputs`:

  Crop-level allocation across all crops. Contains `TO_e` (total output
  value: market sales + imputed farm use value for feed crops),
  `farm_use_e` (imputed value for feed crops, `NA` for cash crops),
  `sum_sales_e_farm` (total crop output value at farm level), and
  `econ_alloc_ratio_crop` (`TO_e` / total crop output value).

- `herd_outputs`:

  Herd-level allocation. Contains `sum_sales_e_farm` (total herd sales
  at farm level), `sum_sales_e_activity` (total sales per species ×
  activity), `econ_alloc_ratio_herd` (output sales / total herd farm
  sales), and `econ_alloc_ratio_herd_activity` (output sales / species ×
  activity sales).

## Details

**Handling of feed crops:**

Feed crops (e.g. fodder maize, grasslands, temporary pastures) typically
have no market sales because they are consumed on-farm by livestock. To
include them in the crop-level economic allocation, a farm use value
(`farm_use_e`) is imputed as follows:

1.  Total herd output value at the farm level is computed (sum of
    `sales_e` across all herd products).

2.  Total on-farm feed dry matter production is computed per crop and
    across all feed crops.

3.  The herd output value is distributed across feed crops
    proportionally to their dry matter production: \$\$farm\\use\\e_i =
    \sum sales\\e^{herd} \times \frac{DM_i}{\sum DM\_{feed}}\$\$

The total output value (`TO_e`) for each crop is then the sum of market
sales and imputed farm use value: \$\$TO\\e = sales\\e +
farm\\use\\e\$\$

This ensures that feed crops receive an economic weight reflecting their
contribution to herd production, enabling a unified economic allocation
across all crops.

**Herd output classification:**

Herd outputs are classified into activities based on pattern matching on
the `output` and `FADN_code_letter` columns:

- `"milk"`: outputs matching `"milk"` or dairy cow codes (`LCOWDAIR`).

- `"meat"`: outputs matching `"meat"`.

- `"eggs"`: outputs matching `"eggs"`.

- `"wool"`: outputs matching `"wool"`.

- `"farm"`: all other herd outputs.

## References

- ISO 14044:2006. Environmental management — Life cycle assessment —
  Requirements and guidelines.

- European Commission (2018). Product Environmental Footprint Category
  Rules Guidance (PEFCR Guidance v6.3).

## Examples

``` r
if (FALSE) { # \dontrun{
# Assuming 'fadn_obj' is a valid FADN2Footprint object
alloc <- f_output_econ_alloc(fadn_obj)

# Farm-level allocation ratios
head(alloc$all_outputs)

# Crop-level allocation ratios (cash + feed with imputed value)
head(alloc$crop_outputs)

# Herd-level allocation ratios
head(alloc$herd_outputs)
} # }
```
