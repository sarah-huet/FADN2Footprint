# Function to estimate feed value `f_feed_value` Estimate the feed value based on EUROSTAT feed stuff prices

Function to estimate feed value `f_feed_value` Estimate the feed value
based on EUROSTAT feed stuff prices

## Usage

``` r
f_feed_value(object)
```

## Arguments

- object:

  An object of class
  [`FADN2Footprint`](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-package.md).

## Value

A list with two elements:

- feed_price_country_year:

  Data frame with feed price per country and year.

- feed_price_year:

  Data frame with average feed price per year across countries.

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
f_feed_value(object = fadn_fict_obj)
#> $feed_price_country_year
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
#> $feed_price_year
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
```
