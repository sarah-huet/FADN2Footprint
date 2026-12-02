# Compute herding practices indicators for dairy cattle from a FADN2Footprint object

f_herding_practices computes a set of herd- and feed-related practice
indicators (yields, livestock density, shares of grassland and protein
crops, feed autonomy, shares of concentrates and soybean meal, maize per
cow, main forage area, etc.) for dairy cattle from a prepared
FADN2Footprint object. The function attempts to return a cached value if
the object already contains computed herding practices at
object@practices\$herding\$general.

## Usage

``` r
f_herding_practices(object, overwrite = FALSE)
```

## Arguments

- object:

  A S4 object of class "FADN2Footprint". The object must contain slots
  used by the function such as @herd, @farm, @output, @traceability and
  may contain cached results at `object@practices$herding$general`.

- overwrite:

  Logical (default FALSE). If FALSE and cached results exist, the
  function returns the cached object and no recomputation is performed.
  If TRUE, existing cached GHGE results are ignored and computations are
  re-run.

## Value

A tibble / data.frame with one row per traceable farm identifier (as
defined by `object@traceability$id_cols)`. Columns include the computed
herd practice indicators listed in Details along with the traceability
columns and some original production quantities used in the calculations
(e.g. prod_t_milk).

## Details

The function:

- validates that the supplied object inherits from the S4 class
  "FADN2Footprint";

- if a cached result is present at `object@practices$herding$general` it
  is returned;

- otherwise it calls internal helper functions (notably f_herd_feed) and
  uses object slots (e.g. @herd, @farm, @output, @traceability) and
  additional data prepared in the object to compute per-farm indicators
  for dairy cows (FADN code letter "LCOWDAIR");

- the computation aggregates feed origin and type into areas and
  dry-matter quantities, computes derived ratios while guarding against
  division-by-zero (returns NA where denominators are zero), and returns
  one row per traceable farm identifier.

The indicators produced include (non-exhaustive):

- yield_l_pha_ps: milk yield (L per ha pseudofarm)

- yield_l_pha: milk yield (L per ha farm / produced feed area)

- yield_l_panim: milk yield (L per dairy cow)

- nb_cow_pha_ps, nb_cow_pha, nb_cow_pMFA: dairy cows per ha (pseudofarm,
  farm, MFA)

- MFA_pcow, MFA_pha_ps, MFA_pha: main forage area per cow / per ha

- ha_perm_grassland_pha_ps, ha_perm_grassland_pha: permanent grassland
  share

- ha_temp_grassland_pha_ps, ha_temp_grassland_pha: temporary grassland
  share

- protein_crop_ha_pha_ps, protein_crop_ha_pha: legumes / protein crops
  share

- feed_autonomy: produced feed / total feed (t DM)

- t_DM_fod_maize: t DM of forage maize per cow

- share_soybean: share of purchased soybean meal (t / total feed t)

- share_concent: share of concentrates (t / total feed t)

Note: this function expects that the input object contains the required
intermediate tables and helper functions (for example f_herd_feed), as
well as the traceability id columns indicated in
`object@traceability$id_cols`.

## See also

f_herd_feed

## Examples

``` r
if (FALSE) { # \dontrun{
# Assume `f` is a pre-built FADN2Footprint object prepared by the package workflow
# and that helper functions (f_herd_feed, etc.) are available.
res <- f_herding_practices(f)
head(res)
} # }
```
