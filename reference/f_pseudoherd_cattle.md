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
#> 213 columns contain only zeros and will be removed.
#> 213 are removed. Their names are stored in `object@traceability$columns$columns_removed`
#> Detected FADN column version: var_common
#> 
#> ~~~ Parsing farm characteristics ~~~
#> Farm-level variables kept in object:
#> # A tibble: 15 × 4
#>    var_common DESCRIPTION                           Comment                Group
#>    <chr>      <chr>                                 <chr>                  <chr>
#>  1 COUNTRY    Country (3 digits FADN acronym)       codes used by DG AGRI… FARM…
#>  2 TF_SUBP4   Subparticular TF (4 digits)           4-digit Calculated by… FARM…
#>  3 TF14       Type of Farming (14)                  farming type classifi… FARM…
#>  4 TF8        Type of Farming (8)                   farming type classifi… FARM…
#>  5 YEAR       Year                                  accounting year        FARM…
#>  6 ALTITUDE   Altitude Code                         code                   GENE…
#>  7 NUTS1      NUTS NUTS1                            only on demand - esti… GENE…
#>  8 NUTS2      NUTS NUTS2                            only on demand - esti… GENE…
#>  9 NUTS3      NUTS NUTS3                            only on demand - esti… GENE…
#> 10 ORGANIC    Organic farming Code                  From 2000              GENE…
#> 11 SIZC       Economic size class (cf. EU typology) Calculated by DG AGRI  GENE…
#> 12 ID         Unique Identifier                     Anonymous code allowi… REFE…
#> 13 SYS02      Farms represented                     number of farm repres… REFE…
#> 14 SE025      Total Utilised Agricultural Area      Area in ha             STAN…
#> 15 SE080      Total livestock units                 in Livestock unit (co… STAN…
#> 
#> ~~~ Parsing crop data ~~~
#> Make sure that your area variables are in hectare and your production variables are in tonnes.
#> Only variables for these crop codes are considered: CYNG, CWINEPGI, CWINEPDO, CWINEOTH, CWHTD, CWHTC, CWDED, CVEGUG, CVEGOTH, CVEGOF, CVEGMG, CUNUSEDLND, CTOMAT, CTOBAC, CSUGCN, CSUGBTTOP, CSUGBT, CSTRBER, CSTNFRUT, CSOYA, CSNFL, CRYE, CRICE, CRG, CRENTOUTLND, CRAPE, CRAISIN, CPOTST, CPOTOTH, CPOTD, CPOT, CPMFRUT, CPERMUG, CPEAR, CPEACH, CPEA, COWSHROT, COWCHRST, COTH, CORANG, CONION, COLVOIL, COLVFR, COLVBY, COLV, COAT, CNUT, CNURS, CMZ, CMUSH, CMELON, CMEDIC, CLTUCE, CLNTL, CLNDREADSOW, CLNDOTH, CLMON, CLINSED, CLEG, CKGAR, CHOP, CHEMP, CGRSXRG, CGRSTMP, CGRSNOUSESUB, CGRPWINPGI, CGRPWINPDO, CGRPWINOTH, CGRPTAB, CGRLC, CFRUTTRPL, CFRUTTMP, CFODRTBR, CFODOTH, CFODMZ, CFLWUG, CFLWOUT, CFLWCUT, CFLWB, CFLW, CFLNDSUB, CFLNDNOSUB, CFLND, CFLAX, CFIBOTH, CCRT, CCRPPROTOTH, CCRPPERMOTH, CCRPOILOTH, CCRPINDOTH, CCRNSWT, CCOTN, CCITRSML, CCITROTH, CCITRFRUT, CCFL, CCEROTH, CBRL, CBERRY, CARAOTH, CARALNDSED, CAPL
#> 
#> We keep only arable and grass land use types (see`data_extra$crops`). We remove other land uses, fallows and rented land (0% of initial crop x farm x year observations) and store them in `object@traceability$other_land_use`
#> 
#> We remove 2 observations (66.67% of initial crop x farm x year observations) that had no area nor production. We store them in `object@traceability$removed_crops`.
#> 
#> ~~~ Parsing herd data ~~~
#> Make sure that your livestock variables are in the same units as those described in the dictionary (i.e., either livestock unit or number of animals).
#> Only variables for these livestock codes are considered: LSOWBRE, LSHEPOTH, LRABOTH, LRABBRE, LPLTROTH, LPLTRBROYL, LPIGOTH, LPIGLET, LPIGFAT, LHENSLAY, LHEIFFAT, LHEIFBRE, LGOATOTH, LGOATBRE, LEWEBRE, LEQD, LCOWOTH, LCOWDAIR, LBOV2, LBOV1_2M, LBOV1_2F, LBOV1
#> 
#> ~~~ Parsing input data ~~~
#> Make sure that your input variables are in the same units as those described in the dictionary (i.e., euros or tonnes).
#> Only these input variables are considered: IGRFEDCNCTRPUR_V, IGRFEDCRSPUR_V, INUSE_Q, IPROT_V, IFULS_V (see dictionnary)
#> 
#> ~~~ Parsing output data ~~~
#> Production variables must use dictionary units (EUR or tonnes).
#> Animal products considered: PWOOL, PMLKSHEP, PMLKGOAT, PMLKCOW, PMLKBUF, PHONEY, PEGGH, PEGGC
#> Crop production and slaughtered animals are included.
#> 
#> ~~~ Building FADN2Footprint object ~~~
#> Data for 1 farms have been gathered into a FADN2Footprint object.
f_pseudoherd_cattle(object = fadn_fict_obj)
#> $rearing_param
#>           ID YEAR COUNTRY rt_LCOWDAIR rt_LCOWOTH  rt_LBOV2 rt_LHEIFFAT
#> 1 FARM_00002 2017     BEL       3.675   2.541702 0.5593854   0.8518519
#>   rt_LBOV1_2M rt_LHEIFBRE rt_LBOV1_2F rt_LBOV1 t_1st_calve_heiffers
#> 1        0.25   0.7970588           1 0.978407              2.41285
#>   offspring_cows rt_LBOV1_2F_fattening rt_LBOV1_2F_breeders t_1st_calve
#> 1      0.8291874                     1                    1    2.410801
#>   offspring_b rt_LBOV1_2F_fattening_rearing rt_LBOV1_2F_fattening_slaughter
#> 1   0.4806202                     0.9721669                               1
#>   rt_LBOV1_2M_rearing rt_LBOV1_2M_slaughter rt_LBOV1_rearing rt_LBOV1_slaughter
#> 1                0.05             0.6785714         0.978407          0.6596154
#> 
#> $pseudoherd
#> # A tibble: 6 × 12
#>   ID         YEAR  COUNTRY FADN_code_letter    Qobs Qobs_milk Qobs_meat species
#>   <chr>      <chr> <chr>   <chr>              <dbl>     <dbl>     <dbl> <chr>  
#> 1 FARM_00002 2017  BEL     LBOV1_2F           0.748         0      0.75 cattle 
#> 2 FARM_00002 2017  BEL     LBOV1              1.39          0      1.39 cattle 
#> 3 FARM_00002 2017  BEL     LBOV2              0.802        NA      0.8  cattle 
#> 4 FARM_00002 2017  BEL     LBOV1_rearing      1.39          0      1.39 cattle 
#> 5 FARM_00002 2017  BEL     LBOV1_2F_breeders NA            NA     NA    cattle 
#> 6 FARM_00002 2017  BEL     LCOWOTH           NA            NA     NA    cattle 
#> # ℹ 4 more variables: Qobs_eggs <dbl>, Qeq_milk <dbl>, Q_max <chr>,
#> #   Qeq_meat <dbl>
#> 
```
