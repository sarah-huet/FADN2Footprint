# Function to estimate agricultural practices based on FADN data `infer_practices` Create a tibble with 4 variables: 'farm_id', 'land_use_type', 'crop', 'A.4.3'

Function to estimate agricultural practices based on FADN data
`infer_practices` Create a tibble with 4 variables: 'farm_id',
'land_use_type', 'crop', 'A.4.3'

## Usage

``` r
infer_practices(object, overwrite = FALSE, account_pseudoherd = TRUE, ...)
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

- account_pseudoherd:

  Logical. Whether to compute pseudo-herd practices.

- ...:

  Additional arguments reserved for future extensions.

## Value

a tibble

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
infer_practices(object = fadn_fict_obj)
#> Error: object 'fadn_fict_obj' not found
```
