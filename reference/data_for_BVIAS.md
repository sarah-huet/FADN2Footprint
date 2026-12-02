# Intermediate functions n°1 for the estimation of BVI for crops `data_for_BVIAS` Create a tibble with the following variables: "farm_id", "crop", "land_use_type", "metric_code", "value", "max", "x_norm", "org_farming"

Intermediate functions n°1 for the estimation of BVI for crops
`data_for_BVIAS` Create a tibble with the following variables:
"farm_id", "crop", "land_use_type", "metric_code", "value", "max",
"x_norm", "org_farming"

## Usage

``` r
data_for_BVIAS(object, ...)
```

## Arguments

- object:

  a FADN2Footprint object

- ...:

  Additional arguments passed to
  [`infer_practices`](https://sarah-huet.github.io/FADN2Footprint/reference/infer_practices.md).

## Value

a tibble

## Examples

``` r
data("mock_data", package = "FADN2Footprint")
dairy_row <- which(
  as.character(mock_data$fadn_fict$TF14) == "45" &
    as.numeric(mock_data$fadn_fict$YEAR) >= 2017
)[1]
fadn_fict <- mock_data$fadn_fict[
  dairy_row, ,
  drop = FALSE
]
fadn_fict_obj = data_4FADN2Footprint(fadn_fict)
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
#> We remove 1 observations (50% of initial crop x farm x year observations) that had no area nor production. We store them in `object@traceability$removed_crops`.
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
data_for_BVIAS(object = fadn_fict_obj, account_pseudoherd = FALSE)
#> We consider that crop productions are recorded as dry matter.
#> 0 observations have no livestock. They receive the average organic N input for farms that do not produce manure (see Methods).
#> 0 observations have not enough N excretion from their livestock. They receive the minimum organic N threshold as a standard value (see Methods).
#> 1 observations have too much N excretion from their livestock. They receive the maximum organic N threshold as a standard value (see Methods).
#> 0 observations have enough and not too much N excretion from their livestock. They spread the total N excreted from their livestock on-farm (see Methods).
#> 
#> Nitrogen fertilization variables are in ton of N ha-1.
#> Using cached values stored in object@practices$crops$N_ferti.
#> We consider that crop productions are recorded as dry matter.
#> We consider that crop productions are recorded as dry matter.
#> Using cached values stored in object@practices$herding$feed.
#>           ID YEAR COUNTRY land_use_type FADN_code_letter      metric_code
#> 1 FARM_01092 2017     BEL        arable            CWHTC   crop_diversity
#> 2 FARM_01092 2017     BEL        arable            CWHTC          N_ferti
#> 3 FARM_01092 2017     BEL        arable            CWHTC share_Nmin_ferti
#> 4 FARM_01092 2017     BEL        arable            CWHTC       pesticides
#> 5 FARM_01092 2017     BEL        arable            CWHTC          tillage
#>          value ORGANIC          max x_norm
#> 1    0.0000000   FALSE           NA      0
#> 2 2543.5050083   FALSE 2543.5050083      1
#> 3    0.9541548   FALSE    0.9541548      1
#> 4  945.1703064   FALSE  945.1703064      1
#> 5 5385.3014061   FALSE 5385.3014061      1
```
