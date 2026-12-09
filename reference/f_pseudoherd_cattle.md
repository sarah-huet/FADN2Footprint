# Estimate off-farm animals of the cattle pseudoherd

f_pseudoherd_cattle models the on-farm cattle rearing process (milk and
meat activities) and estimates the pseudoherd, i.e. the equilibrium
number of animals (Qeq) needed at each rearing stage (juveniles,
fattening, breeders) to sustain observed on-farm production, for both
the milk and meat activities.

## Usage

``` r
f_pseudoherd_cattle(object, overwrite = FALSE)
```

## Arguments

- object:

  An S4 object of class "FADN2Footprint" prepared by the package
  workflow. The function expects the object to provide:

  - object@traceability\$id_cols (vector of id column names used for
    joins),

  - object@farm (for SYS02, NUTS2, COUNTRY),

  - helper function f_herd_rearing_param_cattle to supply rearing
    parameter tables,

  - helper function f_herd_activities to supply observed herd
    activities.

- overwrite:

  Logical (default FALSE). Currently unused within the function body but
  reserved for future caching behavior consistent with other package
  functions.

## Value

A list with:

- rearing_param:

  A tibble of rearing parameters (turnover rates, time to first calving,
  offspring rates) per farm.

- pseudoherd:

  A tibble with one row per farm × livestock category, containing
  observed animal numbers for milk and meat activities (Qobs_milk,
  Qobs_meat) and estimated pseudoherd equilibrium numbers (Qeq_milk,
  Qeq_meat), together with species = "cattle".

## Details

The function proceeds in the following steps:

**1. Model farm rearing process:** rearing parameters (turnover rates,
time to first calving, offspring rates) are obtained from
f_herd_rearing_param_cattle.

**2. On-farm herd activities:** observed animal numbers per livestock
category and activity (milk, meat) are obtained from f_herd_activities,
filtered on cattle.

**3. Estimate pseudoherd:**

- **Milk**: the number of animals involved in the milk activity is taken
  directly from observed dairy cows (LCOWDAIR). The renewal categories
  (LHEIFBRE, LBOV1_2F breeders share, LBOV1) required to sustain the
  dairy herd are then derived from the dairy cow turnover rate and the
  respective category turnover rates.

- **Meat**: on-farm animals are aggregated into three rearing stages —
  juveniles (LBOV1), fattening (LBOV1_2M, LBOV2, LHEIFFAT, LHEIFBRE and
  both shares of LBOV1_2F), and cows that have calved (LCOWOTH and
  LCOWDAIR) as breeders. Missing turnover rates and offspring rates are
  replaced by NUTS2 reference medians, falling back to overall medians
  and clipped at reference thresholds. The rearing stage with the
  highest observed-to-equilibrium animal ratio (Q_max) is used as the
  reference to compute the equilibrium number of animals at each stage
  (Qeq_j_meat, Qeq_f_meat, Qeq_b_meat), accounting for direct sales of
  juveniles (LBOV1_SSN). These stage-level equilibrium numbers are then
  redistributed across individual livestock categories in proportion to
  their observed country-level share within each stage (share_Qobs),
  with both shares of LBOV1_2F allocated to the fattening stage.

## Examples

``` r
data("mock_data", package = "FADN2Footprint")
fadn_fict <- mock_data$fadn_fict[
  which(as.numeric(mock_data$fadn_fict$YEAR) >= 2017)[1], ,
  drop = FALSE
]
fadn_fict_obj <- data_4FADN2Footprint(fadn_fict)
#> FADN2Footprint has only been validated for cereals (TF14=15) and dairy farms (TF14=45).
#> 
#>     Results for other types may be unreliable. Consider filtering your data first.
#> Error in dplyr::filter(var_dict, !is.na(needed_in_FADN2Footprint) & !is.na(var_user)): ℹ In argument: `!is.na(needed_in_FADN2Footprint) & !is.na(var_user)`.
#> Caused by error:
#> ! object 'var_user' not found
f_pseudoherd_cattle(object = fadn_fict_obj)
#> Error: object 'fadn_fict_obj' not found
```
