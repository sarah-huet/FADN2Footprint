# Estimate pseudoherd animals

f_pseudoherd_animals combines species-specific pseudo-herd estimates for
cattle, swine and poultry into a single harmonised table.

## Usage

``` r
f_pseudoherd_animals(object, overwrite = FALSE)
```

## Arguments

- object:

  An S4 object of class "FADN2Footprint" prepared by the package
  workflow, providing all data required by f_pseudoherd_cattle,
  f_pseudoherd_swine and f_pseudoherd_poultry.

- overwrite:

  Logical (default FALSE). If FALSE and cached results exist, the
  function returns the cached object and no recomputation is performed.
  If TRUE, existing cached GHGE results are ignored and computations are
  re-run.

## Value

A tibble combining pseudo-herd estimates for cattle, swine and poultry,
with one row per farm × livestock category, including columns such as:

- FADN_code_letter:

  FADN livestock category code.

- Qobs:

  Observed number of animals in the farm's own herd.

- Qeq_milk:

  Pseudo-herd animal-equivalent derived from milk production/purchase
  not attributable to the observed herd.

- Qeq_meat:

  Pseudo-herd animal-equivalent derived from meat production/purchase.

- Qeq_eggs:

  Pseudo-herd animal-equivalent derived from egg production/purchase
  (poultry only).

## Details

Pseudo-herd animals represent the livestock population that would be
required to sustain production, based on recorded animal on the farm.
This allows accounting for emissions and resource use associated with
purchased or otherwise unaccounted animals under a scope 3 / life cycle
perspective.

The function proceeds as follows:

1.  Species-specific pseudo-herd estimates are computed by calling
    f_pseudoherd_cattle, f_pseudoherd_swine and f_pseudoherd_poultry,
    each returning a list containing a `pseudoherd` element.

2.  The three `pseudoherd` tables are row-bound into a single table.

3.  Rows with no meaningful production or observed herd data (i.e., all
    of Qobs, Qeq_milk, Qeq_meat and Qeq_eggs are NA or zero) are
    dropped.

4.  Rows are filtered to keep only valid, non-aggregated FADN livestock
    codes (as listed in data_extra\$livestock\$FADN_code_letter),
    excluding mixed or composite categories (e.g. "LBOV1_2F_breeders").

## See also

f_pseudoherd_cattle, f_pseudoherd_swine, f_pseudoherd_poultry,
f_GHGE_herd

## Examples

``` r
if (FALSE) { # \dontrun{
# f is a prepared FADN2Footprint object
pseudoherd <- f_pseudoherd_animals(f)
head(pseudoherd)
} # }
```
