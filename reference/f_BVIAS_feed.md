# Estimate biodiversity value-impact scores (BVI) per hectare and per tonne for herd feed

f_BVIAS_feed estimates biodiversity impact (BVI) indicators for feed
consumed by herds (dairy and other livestock) and returns per‑feed-line
results including BVI per hectare (BVI_ha) and BVI per tonne (BVI_t),
together with feeding, area and practice variables used for the
assessment.

## Usage

``` r
f_BVIAS_feed(
  object,
  overwrite = FALSE,
  BVIAS_constants = NULL,
  BVIAS_weights = NULL
)
```

## Arguments

- object:

  An S4 object of class "FADN2Footprint". The object must contain the
  traceability id columns referenced in object@traceability\$id_cols and
  have or be able to compute herd feed details (infer_practices must
  succeed).

- overwrite:

  Logical (default FALSE). If FALSE and cached results exist, the
  function returns the cached object and no recomputation is performed.
  If TRUE, existing cached GHGE results are ignored and computations are
  re-run.

- BVIAS_constants:

  Optional data.frame of model constants (metric codes, land_use_type
  and model parameters). If NULL the function will attempt to retrieve
  constants from object@footprints\$BVIAS\$model_parameters\$constants
  or fall back to package defaults (data_extra\$BVIAS_var_constant).
  Must be a data.frame when provided.

- BVIAS_weights:

  Optional data.frame of model weights used to aggregate per‑metric
  biodiversity values. If NULL the function will attempt to use
  object@footprints\$BVIAS\$model_parameters\$weights or package
  defaults (data_extra\$BVIAS_var_weight). Must be a data.frame when
  provided.

## Value

A tibble/data.frame containing one row per feed detail line (per
traceability id). Returned columns include:

- traceability id columns (as in object@traceability\$id_cols),

- feed descriptors (FADN_code_feed, feed_type, feed_origin,
  Sailley_feed, ...),

- quantity columns (DM_t_livcat, Qobs variants where present),

- area_ha (recomputed area = DM_t_livcat / yield),

- practice variables joined from on‑farm or averaged off‑farm estimates
  (e.g. tillage, N_ferti, pesticides, crop_diversity, mean_field_size,
  ground_cover, ...),

- biodiversity metrics BVI_ha and BVI_t and the yield used to compute
  BVI_t,

- other intermediate variables used in the BVIAS computations.

A tibble/data.frame with per‑feed-line biodiversity impact estimates
(BVI_ha, BVI_t) and supporting variables.

## Details

The function:

- validates that the input is an S4 object of class "FADN2Footprint";

- optionally uses cached results stored at
  object@footprints\$BVIAS\$BVI_feed;

- loads or checks BVIAS model parameter tables (constants and weights)
  either from the provided arguments, from
  object@footprints\$BVIAS\$model_parameters, or from package defaults
  (data_extra\$BVIAS_var_constant and data_extra\$BVIAS_var_weight);

- ensures farm practices are inferred (calls infer_practices internally)
  so that herd feed intake detail and farm practices exist on the
  object;

- computes on‑farm crop impacts via f_BVIAS_crops and joins these to
  produced feed lines, computes off‑farm (purchased) feed impacts by
  joining average practice/impact estimates to purchased feed
  categories, and treats special cases (e.g. soybean meal sourcing and
  adjusted soybean practices/impacts);

- returns a row per feed line (joined with traceability id columns)
  containing feed quantities (DM_t_livcat), area estimates, yield,
  estimated practice variables, and biodiversity impact metrics (BVI_ha,
  BVI_t).

The implementation follows three main steps:

1.  estimate on‑farm vs off‑farm feed quantities and attach farm
    metadata;

2.  estimate on‑farm crop practices & impacts using f_BVIAS_crops;

3.  estimate off‑farm (purchased) crop practice averages and impacts and
    combine results. Soybean meal (imported soybean) is treated using a
    dedicated routine that maps Lindner/Overmars-derived parameters to
    FADN practice space.

## Caching and messages

If a cached result is present at object@footprints\$BVIAS\$BVI_feed the
function prints a message and returns the cached value. If
BVIAS_constants or BVIAS_weights are not supplied, the function will
attempt to use parameters stored in the object and otherwise fall back
to package defaults, printing a message to indicate which source is
used.

## See also

f_BVIAS_crops, infer_practices, data_extra

## Examples

``` r
if (FALSE) { # \dontrun{
# f is a prepared FADN2Footprint object
# Use defaults from the object or package
bvi_feed <- f_BVIAS_feed(f)

# Provide custom constants and weights
bvi_feed_custom <- f_BVIAS_feed(f,
                                BVIAS_constants = my_constants_df,
                                BVIAS_weights = my_weights_df,
                                overwrite = TRUE)
} # }
```
