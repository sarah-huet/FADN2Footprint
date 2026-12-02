# Function to estimate off-farm animals of the cattle herd based on FADN data `f_herd_rearing_param_cattle` Estimate off-farm animals of the cattle herd

Function to estimate off-farm animals of the cattle herd based on FADN
data `f_herd_rearing_param_cattle` Estimate off-farm animals of the
cattle herd

## Usage

``` r
f_herd_rearing_param_cattle(object)
```

## Arguments

- object:

  a FADN2Footprint object

## Value

A list with, for each livestock category:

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
f_herd_rearing_param_cattle(object = fadn_fict_obj)
#>           ID YEAR COUNTRY LBOV1_2F_Qobs LBOV1_Qobs LBOV2_Qobs LBOV1_2F_ON
#> 1 FARM_00002 2017     BEL     0.7481982   1.387559  0.8017858           0
#>   LBOV1_ON LBOV2_ON LBOV1_2F_CN LBOV1_CN  LBOV2_CN LBOV1_2F_PN LBOV1_PN
#> 1 10.29091        0           0 9.454545 0.8060606           0        0
#>   LBOV2_PN LBOV1_2F_SN LBOV1_SN LBOV2_SN LBOV1_2F_SSN LBOV1_SSN LBOV2_SSN
#> 1        0           0        0 1.030303            0         0  1.030235
#>   LBOV1_2F_SRN LBOV1_SRN   LBOV2_SRN LBOV_Qobs LBOV0_X_Qobs LBOV1_2M_Qobs
#> 1            0         0 6.81102e-05         0            0             0
#>   LBOVFAT_X_Qobs LBUFDAIRPRS_Qobs LCALVS_X_Qobs LCOWBUFDAIR_X_Qobs
#> 1              0                0             0                  0
#>   LCOWCUL_X_Qobs LCOWDAIR_Qobs LCOWOTH_Qobs LHEIFBRE_Qobs LHEIFFAT_Qobs LBOV_ON
#> 1              0             0            0             0             0       0
#>   LBOV0_X_ON LBOV1_2M_ON LBOVFAT_X_ON LBUFDAIRPRS_ON LCALVS_X_ON
#> 1          0           0            0              0           0
#>   LCOWBUFDAIR_X_ON LCOWCUL_X_ON LCOWDAIR_ON LCOWOTH_ON LHEIFBRE_ON LHEIFFAT_ON
#> 1                0            0           0          0           0           0
#>   LBOV_CN LBOV0_X_CN LBOV1_2M_CN LBOVFAT_X_CN LBUFDAIRPRS_CN LCALVS_X_CN
#> 1       0          0           0            0              0           0
#>   LCOWBUFDAIR_X_CN LCOWCUL_X_CN LCOWDAIR_CN LCOWOTH_CN LHEIFBRE_CN LHEIFFAT_CN
#> 1                0            0           0          0           0           0
#>   LBOV_PN LBOV0_X_PN LBOV1_2M_PN LBOVFAT_X_PN LBUFDAIRPRS_PN LCALVS_X_PN
#> 1       0          0           0            0              0           0
#>   LCOWBUFDAIR_X_PN LCOWCUL_X_PN LCOWDAIR_PN LCOWOTH_PN LHEIFBRE_PN LHEIFFAT_PN
#> 1                0            0           0          0           0           0
#>   LBOV_SN LBOV0_X_SN LBOV1_2M_SN LBOVFAT_X_SN LBUFDAIRPRS_SN LCALVS_X_SN
#> 1       0          0           0            0              0           0
#>   LCOWBUFDAIR_X_SN LCOWCUL_X_SN LCOWDAIR_SN LCOWOTH_SN LHEIFBRE_SN LHEIFFAT_SN
#> 1                0            0           0          0           0           0
#>   LBOV_SSN LBOV0_X_SSN LBOV1_2M_SSN LBOVFAT_X_SSN LBUFDAIRPRS_SSN LCALVS_X_SSN
#> 1        0           0            0             0               0            0
#>   LCOWBUFDAIR_X_SSN LCOWCUL_X_SSN LCOWDAIR_SSN LCOWOTH_SSN LHEIFBRE_SSN
#> 1                 0             0            0           0            0
#>   LHEIFFAT_SSN LBOV_SRN LBOV0_X_SRN LBOV1_2M_SRN LBOVFAT_X_SRN LBUFDAIRPRS_SRN
#> 1            0        0           0            0             0               0
#>   LCALVS_X_SRN LCOWBUFDAIR_X_SRN LCOWCUL_X_SRN LCOWDAIR_SRN LCOWOTH_SRN
#> 1            0                 0             0            0           0
#>   LHEIFBRE_SRN LHEIFFAT_SRN LCOWDAIR_Fout LCOWDAIR_Fin LCOWOTH_Fout LCOWOTH_Fin
#> 1            0            0             0            0            0           0
#>   LBOV2_Fout LBOV2_Fin LHEIFFAT_Fout LHEIFFAT_Fin LHEIFBRE_Fout LHEIFBRE_Fin
#> 1   1.030303  1.836364             0            0             0            0
#>   LBOV1_2F_Fout LBOV1_2F_Fin LBOV1_2M_Fout LBOV1_2M_Fin LBOV1_Fout LBOV1_Fin
#> 1             0            0      1.836364     1.836364   1.836364         1
#>   rt_LCOWDAIR rt_LCOWOTH  rt_LBOV2 rt_LHEIFFAT rt_LBOV1_2M rt_LHEIFBRE
#> 1       3.675   2.541702 0.5593854   0.8518519        0.25   0.7970588
#>   rt_LBOV1_2F rt_LBOV1 t_1st_calve_heiffers offspring_cows NUTS2    SYS02
#> 1           1 0.978407              2.41285      0.8291874  BE32 86.40525
#>   LBOV1_2F_total_downward LBOV1_2F_total_downward_fattening
#> 1                       0                                 0
#>   LBOV1_2F_total_downward_breeders LBOV1_2F_fattening_prop
#> 1                                0                       0
#>   LBOV1_2F_breeders_prop LBOV1_2F_fattening_Qobs LBOV1_2F_breeders_Qobs
#> 1                      0                       0                      0
#>   LBOV1_2F_fattening_Fout LBOV1_2F_breeders_Fout LBOV1_2F_fattening_Fin
#> 1                       0                      0                      0
#>   LBOV1_2F_breeders_Fin rt_LBOV1_2F_fattening rt_LBOV1_2F_breeders t_1st_calve
#> 1                     0                     1                    1    2.410801
#>   offspring_b LBOV1_2F_fattening_slaughter_prop LBOV1_2F_fattening_rearing_prop
#> 1   0.4806202                                 0                               1
#>   LBOV1_2F_fattening_rearing_Qobs LBOV1_2F_fattening_slaughter_Qobs
#> 1                               0                                 0
#>   LBOV1_2F_fattening_rearing_Fout LBOV1_2F_fattening_slaughter_Fout
#> 1                               0                                 0
#>   LBOV1_2F_fattening_rearing_Fin LBOV1_2F_fattening_slaughter_Fin
#> 1                              0                                0
#>   rt_LBOV1_2F_fattening_rearing rt_LBOV1_2F_fattening_slaughter
#> 1                     0.9721669                               1
#>   LBOV1_2M_slaughter_prop LBOV1_2M_rearing_prop LBOV1_2M_rearing_Qobs
#> 1                       0                     1                     0
#>   LBOV1_2M_slaughter_Qobs LBOV1_2M_rearing_Fout LBOV1_2M_slaughter_Fout
#> 1                       0              1.836364                       0
#>   LBOV1_2M_rearing_Fin LBOV1_2M_slaughter_Fin rt_LBOV1_2M_rearing
#> 1             1.836364                      0                0.05
#>   rt_LBOV1_2M_slaughter LBOV1_slaughter_prop LBOV1_rearing_prop
#> 1             0.6785714                    0                  1
#>   LBOV1_rearing_Qobs LBOV1_slaughter_Qobs LBOV1_rearing_Fout
#> 1           1.387559                    0           1.836364
#>   LBOV1_slaughter_Fout LBOV1_rearing_Fin LBOV1_slaughter_Fin rt_LBOV1_rearing
#> 1                    0                 1                   0         0.978407
#>   rt_LBOV1_slaughter
#> 1          0.6596154
```
