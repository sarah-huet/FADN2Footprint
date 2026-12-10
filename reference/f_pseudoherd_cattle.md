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
#> 232 columns contain only zeros and will be removed.
#> 232 are removed. Their names are stored in `object@traceability$columns$columns_removed`
#> Detected FADN column version: var_common
#> 
#> ~~~ Parsing farm characteristics ~~~
#> Farm-level variables kept in object:
#> # A tibble: 14 × 4
#>    var_common DESCRIPTION                                          Comment Group
#>    <chr>      <chr>                                                <chr>   <chr>
#>  1 ALTITUDE   Altitude zone Table A, General info: 1. the major p… code    GENE…
#>  2 COUNTRY    Country (3 digits FADN acronyms: BEL Belgium, BGR B… codes … FARM…
#>  3 ID         Unique Identifier                                    Anonym… REFE…
#>  4 NUTS1      NUTS NUTS1                                           only o… GENE…
#>  5 NUTS2      NUTS NUTS2                                           only o… GENE…
#>  6 ORGANIC    Organic farming indication using codes from the rel… code    GENE…
#>  7 SE025      Total Utilised Agricultural Area                     Area i… .STD…
#>  8 SE080      Total livestock units                                in Liv… .STD…
#>  9 SIZC       EU Typology Size class, codes 1 to 14 for classess … Calcul… FARM…
#> 10 SYS02      Weight of the sample farm (that is how many farms t… number… REFE…
#> 11 TF_SUBP4   Subparticular TF (4 digits)                          4-digi… FARM…
#> 12 TF14       Type of Farming TF14 (see RICC 1750)                 farmin… FARM…
#> 13 TF8        Type of Farming TF8 (see RICC 1750)                  farmin… FARM…
#> 14 YEAR       Year                                                 accoun… REFE…
#> 
#> ~~~ Parsing crop data ~~~
#> Make sure that your area variables are in hectare and your production variables are in tonnes.
#> Only variables for these crop codes are considered: CYNG, CWINEPGI, CWINEPDO, CWINEOTH, CWHTD, CWHTC, CWDED, CVEGUG, CVEGOTH, CVEGOF, CVEGMG, CUNUSEDLND, CTOMAT, CTOBAC, CSUGCN, CSUGBTTOP, CSUGBT, CSTRBER, CSTNFRUT, CSOYA, CSNFL, CRYE, CRICE, CRG, CRENTOUTLND, CRAPE, CRAISIN, CPOTST, CPOTOTH, CPOTD, CPOT, CPMFRUT, CPERMUG, CPEAR, CPEACH, CPEA, COWSHROT, COWCHRST, COTH, CORANG, CONION, COLVOIL, COLVFR, COLVBY, COLV, COAT, CNUT, CNURS, CMZ, CMUSH, CMELON, CMEDIC, CLTUCE, CLNTL, CLNDREADSOW, CLNDOTH, CLMON, CLINSED, CLEG, CKGAR, CHOP, CHEMP, CGRSXRG, CGRSTMP, CGRSNOUSESUB, CGRPWINPGI, CGRPWINPDO, CGRPWINOTH, CGRPTAB, CGRLC, CFRUTTRPL, CFRUTTMP, CFODRTBR, CFODOTH, CFODMZ, CFLWUG, CFLWOUT, CFLWCUT, CFLWB, CFLW, CFLNDSUB, CFLNDNOSUB, CFLND, CFLAX, CFIBOTH, CCRT, CCRPPROTOTH, CCRPPERMOTH, CCRPOILOTH, CCRPINDOTH, CCRNSWT, CCOTN, CCITRSML, CCITROTH, CCITRFRUT, CCFL, CCEROTH, CBRL, CBERRY, CARAOTH, CARALNDSED, CAPL
#> Error in dplyr::rename((function(df) {    if ("NUTS2" %in% colnames(df)) {        dplyr::left_join(df, ref_yields_nuts2, by = c(NUTS2 = "region",             .forage_year = "year", "forage_type"))    }    else {        dplyr::mutate(df, forage_yield = NA_real_)    }})(dplyr::rename((function(df) {    if ("NUTS3" %in% colnames(df)) {        dplyr::left_join(df, ref_yields_nuts3, by = c(NUTS3 = "region",             .forage_year = "year", "forage_type"))    }    else {        dplyr::mutate(df, forage_yield = NA_real_)    }})((function(df) {    if ("YEAR" %in% colnames(df)) {        dplyr::mutate(df, .forage_year = as.integer(as.character(YEAR)))    }    else {        dplyr::mutate(df, .forage_year = NA_integer_)    }})(dplyr::left_join(dplyr::left_join(crop_df1, forage_crop_mapping,     by = "FADN_code_letter"), dplyr::mutate(dplyr::select(farm_data,     dplyr::all_of(id_cols), dplyr::matches("NUTS")), dplyr::across(dplyr::matches("NUTS"),     as.character)), by = id_cols))), forage_yield_nuts3 = forage_yield)),     forage_yield_nuts2 = forage_yield): Names must be unique.
#> ✖ These names are duplicated:
#>   * "forage_yield_nuts2" at locations 31 and 35.
f_pseudoherd_cattle(object = fadn_fict_obj)
#> Error: object 'fadn_fict_obj' not found
```
