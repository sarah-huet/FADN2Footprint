# Estimate on‑farm produced livestock feed quantities and qualities

f_feed_onfarm estimates the quantity and nutritional quality of feed
produced on each farm in a FADN2Footprint object. It combines crop
production/use data from the FADN object with theoretical livestock
rations (from f_feed_theo_ration) and external feed‑tables to (1)
estimate how much of on‑farm crop production is used as livestock feed,
(2) allocate produced feed across livestock categories, and (3) compute
nutritional summaries (dry matter, gross energy, crude protein, ash) for
the produced feed.

## Usage

``` r
f_feed_onfarm(object, overwrite = FALSE, ...)
```

## Arguments

- object:

  An object of class
  [`FADN2Footprint`](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-package.md).

- overwrite:

  Logical (default FALSE). If FALSE and cached results exist, the
  function returns the cached object and no recomputation is performed.
  If TRUE, existing cached GHGE results are ignored and computations are
  re-run.

- ...:

  Additional arguments.

## Value

A tibble/data.frame with one or more rows per traceable farm and feed
line containing:

- traceability id columns (as in object@traceability\$id_cols),

- FADN_code_letter (crop FADN code) and FADN_code_feed (mapped feed
  code),

- feed_type and Sailley_feed (feed naming used for feed tables),

- yield (crop yield in tonnes of dry matter per hectare, when
  available),

- DM_t_livcat: produced feed dry matter (tonnes),

- GE_MJ_livcat, GE_kcal_livcat: gross energy totals for the produced
  feed,

- CP_t_livcat: crude protein (tonnes) contained in the produced feed,

- Ash_t_livcat: ash (tonnes) contained in the produced feed.

Rows with zero produced DM are filtered out.

## Details

The function implements the following main steps:

- validate that `object` is an S4 object of class "FADN2Footprint";

- use cached results from object@practices\$herding\$feed\$feed_produced
  when available and `overwrite = FALSE`;

- compute theoretical livestock rations with f_feed_theo_ration(object);

- identify crops that are used as feed (using package data_extra\$crops
  feed_type) and compute on‑farm feed quantity as production minus
  sales;

- join theoretical ration lines to FADN crop codes using a Sailley
  crosswalk (data_extra\$Sailley_2021_feed_flows) restricted to flows
  marked as produced on farm, then allocate on‑farm crop feed to
  livestock categories in proportion to the theoretical crop demand
  (th_DMI_t_livcat_y);

- attach average feed quality values (GE, CP, Ash) from feed tables
  (data_extra\$feed_table_all_as_fed) aggregated by Sailley feed name
  and compute per‑farm totals: DM_t_livcat, GE (MJ and kcal),
  CP_t_livcat, Ash_t_livcat;

- return a tibble with one (or more) rows per farm/crop/feed line
  containing the produced feed quantity and nutritional summaries.

Important assumptions and notes:

- Crop production is treated as as-fed, except production imputed from
  Copernicus dry-matter forage yields. The yield is converted to dry
  matter using whole-crop references where available, or otherwise the
  existing crop-to-feed crosswalk. The latter can include processed
  feeds: for example, green maize is matched to grain maize and grass to
  dehydrated grass, so their dry matter fractions are approximations.

- The function assumes co‑products (e.g. oilseed meals, bran) are
  treated as purchased rather than produced on farm (see TODO in code).
  Only crops flagged as feed in data_extra\$crops are considered.

- The theoretical ration is used only to allocate produced feed across
  livestock categories, not to change total on‑farm production
  quantities.

- The function depends on package data tables (data_extra\$crops,
  data_extra\$Sailley_2021_feed_flows,
  data_extra\$feed_table_all_as_fed) and on the helper
  f_feed_theo_ration; these must be available in the package environment
  and compatible with the FADN2Footprint object structure.

## See also

f_feed_theo_ration

## Examples

``` r
if (FALSE) { # \dontrun{
# f is a prepared FADN2Footprint object
# Estimate on‑farm produced feed (uses cache unless overwrite = TRUE)
feed_prod <- f_feed_onfarm(f)
head(feed_prod)

# Force recomputation
feed_prod2 <- f_feed_onfarm(f, overwrite = TRUE)
} # }
```
