# Function to estimate theoretical rations of feed by livestock category `f_feed_theo_ration` Estimate the theoretical herd ration of the farm per livestock category and per crop using the total amount of dry matter per livestock category in AROPAJ and the total dry matter per crop in Sailley.

Function to estimate theoretical rations of feed by livestock category
`f_feed_theo_ration` Estimate the theoretical herd ration of the farm
per livestock category and per crop using the total amount of dry matter
per livestock category in AROPAJ and the total dry matter per crop in
Sailley.

## Usage

``` r
f_feed_theo_ration(object)
```

## Arguments

- object:

  An object of class
  [`FADN2Footprint`](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-package.md).

## Value

A list with the following data frames:

- AROPAJ_ref_ration: reference total amount of feed per livestock
  category (in ton of dry matter per livestock unit per year)

- Sailley_ref_feed_allocation: reference total amount of feed per crop
  and herd orientation (e.g., milk, meat) (in ton of dry matter per
  year)

- feed_value: reference feed price information (see th_feed_value)

- th_feed_ration: the theoretical ration of each farm herd (for each
  crop, in total ton of dry matter per year and in ton of dry matter per
  livestock unit per year)

- th_feed_value: the theoretical feed value per crop and feed type

## Examples

``` r
data("mock_data", package = "FADN2Footprint")
fadn_fict <- mock_data$fadn_fict[
  which(as.numeric(mock_data$fadn_fict$YEAR) >= 2017)[1], ,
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
f_feed_theo_ration(object = fadn_fict_obj)
#> $AROPAJ_ref_ration
#>    FADN_code_letter AROPAJ_DMI_t_LU_y
#> 1          LANIMOTH               NaN
#> 2       LANIMOTH868               NaN
#> 3          LBEERABB               NaN
#> 4             LBEES               NaN
#> 5              LBOV               NaN
#> 6           LBOV0_X               NaN
#> 7             LBOV1         1.4268049
#> 8          LBOV1_2F         3.0662901
#> 9          LBOV1_2M         4.2733192
#> 10            LBOV2         5.6201780
#> 11        LBOVFAT_X               NaN
#> 12      LBUFDAIRPRS               NaN
#> 13         LCALVS_X               NaN
#> 14    LCOWBUFDAIR_X               NaN
#> 15        LCOWCUL_X               NaN
#> 16         LCOWDAIR         7.3547759
#> 17          LCOWOTH         5.7220279
#> 18             LEQD         4.5000000
#> 19          LEWEBRE         0.8043608
#> 20         LGOATBRE         1.1380062
#> 21       LGOATBREED         1.1380062
#> 22         LGOATOTH         1.1380062
#> 23         LGRPANIM               NaN
#> 24         LHEIFBRE         4.9046383
#> 25         LHEIFFAT         4.1563906
#> 26         LHENSLAY         3.5731730
#> 27             LPIG               NaN
#> 28          LPIGFAT         1.1010489
#> 29          LPIGLET         1.1010489
#> 30          LPIGOTH         1.1010489
#> 31            LPLTR               NaN
#> 32       LPLTRBROYL         3.5731730
#> 33         LPLTROTH         3.5731730
#> 34          LRABBRE         3.5731730
#> 35          LRABOTH         3.5731730
#> 36        LSHEEPEWE               NaN
#> 37         LSHEPOTH         0.8043608
#> 38          LSOWBRE         1.1010489
#> 39         LTOTANIM               NaN
#> 
#> $Sailley_ref_feed_allocation
#> # A tibble: 210 × 11
#>    Sailley_feed             FADN_code_feed Sailley_livestock raw_flow rel_weight
#>    <chr>                    <chr>          <chr>                <dbl>      <dbl>
#>  1 Total_matieres_premiere… NA             Bovins_laitiers_…     8446          0
#>  2 Total_matieres_premiere… NA             Bovins_à_viande       4019          0
#>  3 Total_matieres_premiere… NA             Porcs                 7767          0
#>  4 Total_matieres_premiere… NA             Volailles_de_cha…     6090          0
#>  5 Total_matieres_premiere… NA             Volaille_de_ponte     3255          0
#>  6 Total_matieres_premiere… NA             Caprins                404          0
#>  7 Total_matieres_premiere… NA             Ovins_laitiers         282          0
#>  8 Total_matieres_premiere… NA             Ovins_à_viande         521          0
#>  9 Total_matieres_premiere… NA             Equins                 309          0
#> 10 Total_matieres_premiere… NA             Lapins                 399          0
#> # ℹ 200 more rows
#> # ℹ 6 more variables: Total_matieres_premieres_concentrees <dbl>,
#> #   Total_Fourrages <dbl>, feed_type <chr>, rel_weight_p100 <dbl>,
#> #   relweight_feed <dbl>, ref_p100_feed <dbl>
#> 
#> $feed_value
#> $feed_value$feed_price_country_year
#> # A tibble: 11,286 × 7
#>    Sailley_feed feed_type EUROSTAT_feedstuff Country_ISO_3166_1_A3 year  euros_t
#>    <chr>        <chr>     <chr>              <chr>                 <chr>   <dbl>
#>  1 Cereales     feed_con… fodder_wheat       BEL                   2014     190.
#>  2 Cereales     feed_con… fodder_wheat       BEL                   2015     182.
#>  3 Cereales     feed_con… fodder_wheat       BEL                   2016     167.
#>  4 Cereales     feed_con… fodder_wheat       BEL                   2017     173.
#>  5 Cereales     feed_con… fodder_wheat       BEL                   2018     186.
#>  6 Cereales     feed_con… fodder_wheat       BEL                   2019     192.
#>  7 Cereales     feed_con… fodder_wheat       BEL                   2020     195.
#>  8 Cereales     feed_con… fodder_wheat       BEL                   2021     240.
#>  9 Cereales     feed_con… fodder_wheat       BEL                   2022     335.
#> 10 Cereales     feed_con… fodder_wheat       BEL                   2023     270.
#> # ℹ 11,276 more rows
#> # ℹ 1 more variable: YEAR <chr>
#> 
#> $feed_value$feed_price_year
#> # A tibble: 418 × 4
#>    YEAR  Sailley_feed EUROSTAT_feedstuff euros_t
#>    <chr> <chr>        <chr>                <dbl>
#>  1 2014  Cereales     fodder_wheat          190.
#>  2 2015  Cereales     fodder_wheat          182.
#>  3 2016  Cereales     fodder_wheat          167.
#>  4 2017  Cereales     fodder_wheat          173.
#>  5 2018  Cereales     fodder_wheat          186.
#>  6 2019  Cereales     fodder_wheat          192.
#>  7 2020  Cereales     fodder_wheat          195.
#>  8 2021  Cereales     fodder_wheat          240.
#>  9 2022  Cereales     fodder_wheat          335.
#> 10 2023  Cereales     fodder_wheat          270.
#> # ℹ 408 more rows
#> 
#> 
#> $th_feed_ration
#> # A tibble: 63 × 15
#>    ID         YEAR  COUNTRY FADN_code_letter species livestock_unit_coef  Qobs
#>    <chr>      <chr> <chr>   <chr>            <chr>                 <dbl> <dbl>
#>  1 FARM_00002 2017  BEL     LBOV1_2F         cattle                  0.7 0.748
#>  2 FARM_00002 2017  BEL     LBOV1_2F         cattle                  0.7 0.748
#>  3 FARM_00002 2017  BEL     LBOV1_2F         cattle                  0.7 0.748
#>  4 FARM_00002 2017  BEL     LBOV1_2F         cattle                  0.7 0.748
#>  5 FARM_00002 2017  BEL     LBOV1_2F         cattle                  0.7 0.748
#>  6 FARM_00002 2017  BEL     LBOV1_2F         cattle                  0.7 0.748
#>  7 FARM_00002 2017  BEL     LBOV1_2F         cattle                  0.7 0.748
#>  8 FARM_00002 2017  BEL     LBOV1_2F         cattle                  0.7 0.748
#>  9 FARM_00002 2017  BEL     LBOV1_2F         cattle                  0.7 0.748
#> 10 FARM_00002 2017  BEL     LBOV1_2F         cattle                  0.7 0.748
#> # ℹ 53 more rows
#> # ℹ 8 more variables: Qobs_LU <dbl>, AROPAJ_DMI_t_LU_y <dbl>,
#> #   th_total_DMI_t_livcat_y <dbl>, Sailley_livestock <chr>, Sailley_feed <chr>,
#> #   feed_type <chr>, ref_p100_feed <dbl>, th_DMI_t_livcat_y <dbl>
#> 
#> $th_feed_value
#> # A tibble: 63 × 20
#>    ID         YEAR  COUNTRY FADN_code_letter species livestock_unit_coef  Qobs
#>    <chr>      <chr> <chr>   <chr>            <chr>                 <dbl> <dbl>
#>  1 FARM_00002 2017  BEL     LBOV1_2F         grazing                 0.7 0.748
#>  2 FARM_00002 2017  BEL     LBOV1_2F         grazing                 0.7 0.748
#>  3 FARM_00002 2017  BEL     LBOV1_2F         grazing                 0.7 0.748
#>  4 FARM_00002 2017  BEL     LBOV1_2F         grazing                 0.7 0.748
#>  5 FARM_00002 2017  BEL     LBOV1_2F         grazing                 0.7 0.748
#>  6 FARM_00002 2017  BEL     LBOV1_2F         grazing                 0.7 0.748
#>  7 FARM_00002 2017  BEL     LBOV1_2F         grazing                 0.7 0.748
#>  8 FARM_00002 2017  BEL     LBOV1_2F         grazing                 0.7 0.748
#>  9 FARM_00002 2017  BEL     LBOV1_2F         grazing                 0.7 0.748
#> 10 FARM_00002 2017  BEL     LBOV1_2F         grazing                 0.7 0.748
#> # ℹ 53 more rows
#> # ℹ 13 more variables: Qobs_LU <dbl>, AROPAJ_DMI_t_LU_y <dbl>,
#> #   th_total_DMI_t_livcat_y <dbl>, Sailley_livestock <chr>, Sailley_feed <chr>,
#> #   feed_type <chr>, ref_p100_feed <dbl>, th_DMI_t_livcat_y <dbl>,
#> #   Country_ISO_3166_1_A3 <chr>, euros_t <dbl>, th_crop_value <dbl>,
#> #   th_feed_type_value <dbl>, th_crop_value_p100_feed_type <dbl>
#> 
```
