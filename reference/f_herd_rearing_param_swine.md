# Function to estimate off-farm animals of the swine herd based on FADN data `f_herd_rearing_param_swine` Estimate off-farm animals of the swine herd

Function to estimate off-farm animals of the swine herd based on FADN
data `f_herd_rearing_param_swine` Estimate off-farm animals of the swine
herd

## Usage

``` r
f_herd_rearing_param_swine(object)
```

## Arguments

- object:

  a FADN2Footprint object

## Value

A tibble with, for each livestock category:

- Q_obs: the number of animals observed in the farm (in number of heads)

- Q_obs_pseudo: the number of animals of the pseudo-herd (in number of
  heads)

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
f_herd_rearing_param_swine(object = fadn_fict_obj)
#>           ID YEAR COUNTRY NA_Qobs NA_ON NA_CN NA_PN NA_SN LPIG_Qobs
#> 1 FARM_00002 2017     BEL       0     0     0     0     0         0
#>   LPIGFAT_Qobs LPIGLET_Qobs LPIGOTH_Qobs LSOWBRE_Qobs LPIG_ON LPIGFAT_ON
#> 1            0            0            0            0       0          0
#>   LPIGLET_ON LPIGOTH_ON LSOWBRE_ON LPIG_CN LPIGFAT_CN LPIGLET_CN LPIGOTH_CN
#> 1          0          0          0       0          0          0          0
#>   LSOWBRE_CN LPIG_PN LPIGFAT_PN LPIGLET_PN LPIGOTH_PN LSOWBRE_PN LPIG_SN
#> 1          0       0          0          0          0          0       0
#>   LPIGFAT_SN LPIGLET_SN LPIGOTH_SN LSOWBRE_SN LSOWBRE_Fout LSOWBRE_Fin
#> 1          0          0          0          0            0           0
#>   LPIGOTH_Fout LPIGOTH_Fin LPIGFAT_Fout LPIGFAT_Fin LPIGLET_Fout LPIGLET_Fin
#> 1            0           0            0           0            0           0
#>   rt_LSOWBRE rt_LPIGOTH rt_LPIGFAT rt_LPIGLET offspring_LSOWBRE NUTS2    SYS02
#> 1   2.971222          1  0.3570637  0.1930662          18.58003  BE32 86.40525
```
