# Estimate livestock nitrogen excretion by species and herd category

f_n_excr estimates annual nitrogen (N) excretion per animal and per herd
category for farms contained in a FADN2Footprint object. The function
combines estimated feed intake (produced + purchased) with species- and
category-specific physiological equations following IPCC guidance (IPCC
2006/2019/2023) to compute N intake, N retention and N excretion (kg N
animal⁻¹ yr⁻¹ and kg N livestock category⁻¹ yr⁻¹). Results are returned
for the main livestock groups (cattle, swine, poultry, sheep, goats).

## Usage

``` r
f_n_excr(object, overwrite = FALSE)
```

## Arguments

- object:

  An S4 object of class "FADN2Footprint". The object must contain the
  usual package slots used by feed/herd helpers (e.g.
  `object@traceability$id_cols`, `object@herd`, `object@output` and
  `data_extra` accessible in the package environment).

- overwrite:

  Logical (default FALSE). If FALSE and
  `object@practices$herding$N_excretion` exists the cached value is
  returned. If TRUE the computation is rerun and the result should be
  stored by the caller if caching is desired.

## Value

A named list with elements for each major livestock group:

- cattle: tibble with per‑farm / per‑FADN category variables including
  GE_DMI_MJ_anim_day, Nin_DMI_kgN_anim_day, Nin_IPCC_kgN_anim_day,
  N_retention (daily), Nex_kgN_anim_y (annual per animal),
  Nex_kgN_livcat_y (annual per herd category), and intermediate IPCC
  variables (NE_m, NE_g, DE, REM, REG, GE_IPCC_MJ_anim_day, CP, etc.);

- swine, poultry, sheep, goats: tibbles with DMI-based Nin_DMI and
  annual Nex_kgN_anim_y and Nex_kgN_livcat_y using the retention
  fractions or formulas indicated in the code.

All returned tables keep the traceability id columns
(`object@traceability$id_cols`) and FADN_code_letter. Units:
Nex_kgN_anim_y and Nex_kgN_livcat_y are in kg N per animal per year and
kg N per livestock category per year, respectively.

## Details

Workflow and main choices:

- Input validation: the function requires an S4 object of class
  "FADN2Footprint".

- Caching: if `object@practices$herding$N_excretion` exists and
  overwrite = FALSE, the cached value is returned.

- Feed intake: herd feed intake is obtained via f_herd_feed(object). The
  function uses the aggregated per-animal dry matter intake (DM_t_anim),
  GE, CP and other nutritional indicators from that helper.

- Grazing share: for cattle the fraction of grazed feed (Herbe_paturee)
  is estimated from the detailed feed_intake table and used to adjust
  activity energy (NE_a) in IPCC equations.

- Two approaches for estimating N intake for cattle are implemented: (1)
  direct estimation from observed DMI and crop CP (Nin_DMI), and (2)
  calculation from IPCC energy-based equations (Nin_IPCC). In the
  current implementation the DMI-based pathway (Nin_DMI) is used to
  derive Nex_kgN_anim_y (see code TODOs and comments for alternatives).

- For swine, poultry, sheep and goats, N intake is computed from DMI and
  CP (Equation 10.32 / 10.32A style) and an assumed retention fraction
  (Table 10.20 style) is applied to estimate excretion (Tier 2
  approach).

- The cattle block implements IPCC-style calculations for:

  - Net energy for maintenance (NE_m), activity (NE_a), growth (NE_g),
    lactation (NE_l), pregnancy (NE_p), digestibility (DE), REM/REG and
    GE_IPCC_MJ_anim_day; CP and weights are assigned by IPCC mix
    categories; milk protein and retention are computed following IPCC
    equations.

Important methodological notes:

- The function relies heavily on outputs from f_herd_feed and the
  package data table data_extra\$livestock (to map FADN categories to
  IPCC mix categories). Ensure those helpers/data are available and
  appropriate for the country/region under study.

- Several fixed choices and defaults are coded (e.g. average live
  weights, retention fractions, default milk fat), matching IPCC tables
  used for "Western Europe". Review and adapt these to national
  parameters where possible (for higher tier accuracy).

- The implementation contains TODO notes and simple choices (e.g. using
  the DMI-based Nex by default). Users aiming for strict Tier 2/3
  accounting should inspect and, if needed, modify the
  selection/averaging logic.

## References

- IPCC Guidelines for National Greenhouse Gas Inventories (relevant
  chapters on livestock; 2006 / 2019 / 2023 as used in the code).

- Jayet et al. (2023) — AROPAJ model reference used to derive DMI
  requirements.

- Sailley et al. (2021) — national species feed volumes (see
  FADN2Footprint::data_extra\$Sailley_2021_feed_flows).

## See also

f_herd_feed, f_feed_onfarm, f_feed_offfarm, data_extra\$livestock

## Examples

``` r
if (FALSE) { # \dontrun{
# f is a prepared FADN2Footprint object
N_excretion <- f_n_excr(f)
# Inspect cattle excretion rates
head(N_excretion$cattle)
# Force recomputation
N_excretion2 <- f_n_excr(f, overwrite = TRUE)
} # }
```
