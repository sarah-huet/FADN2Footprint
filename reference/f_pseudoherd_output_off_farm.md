# Estimate off-farm pseudoherd output (meat and living animals)

f_pseudoherd_output_off_farm estimates the production (meat and living
animals sold) attributable to off-farm pseudoherd animals, by assigning
NUTS2/national average sales shares, sales values and live weights to
the number of estimated off-farm animals.

## Usage

``` r
f_pseudoherd_output_off_farm(object, overwrite = FALSE)
```

## Arguments

- object:

  An S4 object of class "FADN2Footprint" prepared by the package
  workflow, providing `object@traceability$id_cols`, `object@herd`,
  `object@farm` (NUTS2, SYS02), and
  `object@practices$herding$pseudoherd$output_off_farm` (for caching).

- overwrite:

  Logical. If TRUE, forces recomputation instead of reusing cached
  values stored in
  `object@practices$herding$pseudoherd$output_off_farm`. Default is
  FALSE.

## Value

A list with two elements:

- pseudoherd_output_meat:

  A tibble with one row per farm × livestock category
  (FADN_code_letter), containing the output category, species, number of
  animals sold (sales_nb), estimated meat production (prod_t), sales
  tonnage (sales_t) and sales value (sales_e) attributable to off-farm
  animals.

- pseudoherd_output_living_animals:

  A tibble with one row per farm × livestock category, containing the
  output category ("living_animals"), species, number of animals
  produced/sold (prod_nb, sales_nb) and sales value (sales_e)
  attributable to off-farm animals sold for rearing.

## Details

The function proceeds in the following steps:

**1. Cache check:** if
`object@practices$herding$pseudoherd$output_off_farm` is already
populated and `overwrite` is FALSE, the cached value is returned
directly.

**2. Estimate off-farm animal numbers:** the pseudoherd animals
(f_pseudoherd_animals) provide, for each farm and livestock category,
the observed number of animals on-farm (Qobs) and the estimated total
(on-farm + off-farm) equivalent number (Qeq). The off-farm number of
animals involved in the meat activity is computed as Qofffarm_meat =
Qeq_meat - Qobs_meat. Note that milk production is not estimated
off-farm, since there are no off-farm dairy cows.

**3. Average sales shares and ratios:** using h_average_practices,
national/NUTS2 average shares and ratios are computed from
`object@herd`, weighted by SYS02:

- share_SSN, share_SRN: shares of animals sold for slaughter (SSN) and
  for rearing/further production (SRN);

- prop_SSN_Qobs, prop_SRN_Qobs: proportion of observed animals (Qobs)
  sold for slaughter or rearing;

- ratio_SS_V_N, ratio_SR_V_N: ratio of sales value to sales number for
  slaughter (SSV / SSN) and rearing (SRV / SRN) sales.

These averages are computed primarily at the FADN_code_letter × YEAR ×
COUNTRY × NUTS2 level, falling back to FADN_code_letter × YEAR × COUNTRY
when NUTS2-level data is insufficient.

**4. Allocate off-farm sales:** the estimated off-farm animal numbers
(Qofffarm_meat) are split between slaughter and rearing sales using the
average proportions (prop_SSN_Qobs, prop_SRN_Qobs), and corresponding
sales values are derived using the average value-to-number ratios
(ratio_SS_V_N, ratio_SR_V_N).

**5. Assign live weights:** average live weights (live_weight_kg, kg per
head) are derived per FADN_code_letter, country and year from
`UNFCCC_data$table3As2`, whose UNFCCC categories are mapped to
FADN_code_letter when the data are built. Missing country-year weights
are replaced by the mean of the same FADN_code_letter and country across
years, then by the mean of the FADN_code_letter across all countries and
years.

**6. Build output tables:**

- **Meat**: for each farm and livestock category, the number of animals
  sold for slaughter off-farm (sales_nb_offfarm_SSN) is converted to
  production in tonnes (prod_t) using the assigned live weight, and
  associated with an output category (meat_veal, meat_cull_cow,
  meat_beef, meat_pork, meat_chicken, or meat), sales value (sales_e)
  and sales tonnage (sales_t).

- **Living animals**: for each farm and livestock category, the number
  of animals sold off-farm for rearing (sales_nb_offfarm_SRN) is
  reported as prod_nb/sales_nb along with the corresponding sales value
  (sales_e).

## See also

f_pseudoherd_animals, h_average_practices,
f_GHGE_pseudoherd_output_cattle

## Examples

``` r
if (FALSE) { # \dontrun{
# f is a prepared FADN2Footprint object
off_farm_output <- f_pseudoherd_output_off_farm(f)
head(off_farm_output$pseudoherd_output_meat)
head(off_farm_output$pseudoherd_output_living_animals)
} # }
```
