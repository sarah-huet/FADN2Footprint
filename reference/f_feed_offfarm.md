# Estimate off‑farm (purchased) livestock feed quantities and qualities

f_feed_offfarm estimates the quantity and nutritional quality of feed
purchased by each farm in a FADN2Footprint object. It combines farm
purchase values recorded in the FADN input table with theoretical
livestock ration/value shares (from f_feed_theo_ration) and external
feed tables to: (1) allocate purchased feed value to feed types and
crops, (2) convert allocated value to tonnes using price/€-to-tonne
conversion factors, and (3) compute nutritional summaries (dry matter,
gross energy, crude protein, ash) for the purchased feed.

## Usage

``` r
f_feed_offfarm(object, overwrite = FALSE)
```

## Arguments

- object:

  An S4 object of class "FADN2Footprint". The object must contain the
  usual slots used by the package (for example: object@input,
  object@traceability\$id_cols) and be prepared so helper functions
  (f_feed_theo_ration) operate correctly.

- overwrite:

  Logical (default FALSE). If FALSE and cached results exist, the
  function returns the cached object and no recomputation is performed.
  If TRUE, existing cached GHGE results are ignored and computations are
  re-run.

## Value

A tibble/data.frame with one or more rows per traceable farm and feed
line containing:

- traceability id columns (as in object@traceability\$id_cols),

- FADN_code_letter (crop FADN code),

- feed_type and Sailley_feed (feed naming used for feed tables),

- yield: average crop yield in tonnes of dry matter per hectare,

- DM_t_crop: purchased feed dry matter (tonnes),

- GE_MJ_crop, GE_kcal_crop: gross energy totals for the purchased feed,

- CP_t_crop: crude protein (tonnes) contained in the purchased feed,

- Ash_t_crop: ash (tonnes) contained in the purchased feed.

Rows with zero purchased DM are filtered out.

## Details

The function executes the following sequence:

- validate that `object` inherits from the S4 class "FADN2Footprint";

- return cached results from
  object@practices\$herding\$feed\$feed_purchased if present and
  `overwrite = FALSE`;

- compute theoretical ration/value shares using
  f_feed_theo_ration(object);

- extract farm purchase variables (columns matching "feed_purch\_\*")
  from object@input and pivot to long format to obtain per‑farm feed
  purchase values in EUR. The function recognises concentrate vs rough
  feed and maps to species groups (grazing, swine, poultry) based on the
  purchase variable name;

- join theoretical per‑crop/per‑feed value shares to the purchase values
  and allocate purchased value among crops and livestock categories
  using the th_feed\$th_feed_value table (th_crop_value_p100_feed_type);

- convert allocated values to physical tonnes using an euros_t
  conversion factor (expected to be supplied in th_feed tables);

- attach average feed quality values (GE, CP, Ash) from feed tables
  (data_extra\$feed_table_all_as_fed aggregated by Sailley feed) and
  compute per‑farm totals: DM_t_crop, GE (MJ and kcal), CP_t_crop,
  Ash_t_crop;

- return a tibble with one (or more) rows per farm / feed line with
  produced purchased feed quantities and nutritional summaries. Rows
  with zero DM are filtered out.

Important assumptions and notes:

- The conversion from euros to tonnes (euros_t) is provided by the
  theoretical ration/value outputs (th_feed) and reflects price
  information or default conversion data; the function does not itself
  estimate prices.

- Theoretical ration/value shares come from f_feed_theo_ration(object)
  and must include fields used for joining and allocation (feed_type,
  species, th_crop_value_p100_feed_type, euros_t, FADN_code_letter,
  Sailley_feed, ...).

- The function depends on package data tables
  (data_extra\$Sailley_2021_feed_flows,
  data_extra\$feed_table_all_as_fed) and on the helper
  f_feed_theo_ration; these must be present and consistent with the
  FADN2Footprint object.

- Purchased-feed yields use average FADN crop yields, assumed as-fed and
  converted using whole-crop references where available or the existing
  crop-to-feed crosswalk otherwise. Processed feeds in the crosswalk
  provide approximate, not necessarily fresh-crop, dry matter fractions.
  A warning identifies feed categories whose average yield excludes
  crops without a dry matter reference. This does not imply that feed
  dry matter content is missing: that is estimated separately from the
  as-fed table.

## See also

f_feed_theo_ration, f_feed_onfarm

## Examples

``` r
if (FALSE) { # \dontrun{
# f is a prepared FADN2Footprint object
# Estimate purchased feed (uses cache unless overwrite = TRUE)
feed_purch <- f_feed_offfarm(f)
head(feed_purch)

# Force recomputation
feed_purch2 <- f_feed_offfarm(f, overwrite = TRUE)
} # }
```
