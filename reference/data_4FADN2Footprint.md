# Constructor: Build a `FADN2Footprint` object from raw FADN data

Creates a standardized
[FADN2Footprint](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-class.md)
object from (EU or national) raw FADN microdata. The constructor (i)
optionally removes numeric columns that contain only zeros, (ii) infers
the naming/version scheme of the provided FADN variables using
`var_dict`, (iii) harmonizes column names to the `var_common` convention
when needed, and (iv) parses the input dataset into internal tables
(farm, crop, herd, inputs, outputs). A `traceability` slot is populated
to keep track of key transformations (e.g., removed columns, mapping
decisions).

## Usage

``` r
data_4FADN2Footprint(
  df,
  landscape_metrics = NULL,
  var_dict = dict_FADN,
  id_cols = c("ID", "YEAR", "COUNTRY"),
  ...
)
```

## Arguments

- df:

  A `data.frame` containing raw FADN data at farm-year level (wide
  format), including identifiers (see `id_cols`) and the variables
  required by FADN2Footprint according to `var_dict`.

- landscape_metrics:

  Optional. A `data.frame` containing landscape metrics (e.g., hedge
  density, mean field size, ground cover). If provided, it is stored in
  the `landscape_metrics` slot and may later be used for practice
  indicators and footprint calculations.

- var_dict:

  A `data.frame` mapping variable names across FADN versions to a common
  naming scheme. Must include at least a `var_common` column. Can
  additionally include `var_pre2014`, `var_post2014`, and/or `var_user`
  (user-defined variables). If `NULL`, the internal dataset `dict_FADN`
  is used.

- id_cols:

  A character vector giving the identifier column names present in `df`.
  Must include at least `"ID"`, `"YEAR"`, and `"COUNTRY"`. Defaults to
  `c("ID", "YEAR", "COUNTRY")`.

- ...:

  Reserved for future extensions.

## Value

An S4 object of class
[FADN2Footprint](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-class.md).

## Details

The returned object is an S4 instance of class
[FADN2Footprint](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-class.md)
with the following main slots:

- `farm`: parsed farm characteristics table.

- `crop`: parsed crop/activity table.

- `herd`: parsed livestock/herd table.

- `input`: parsed input-use table (restricted to supported inputs).

- `output`: a list of parsed output components.

- `landscape_metrics`: user-provided landscape metrics (or `NULL`).

- `practices`: initialized list of practice indicators (mostly `NULL`).

- `footprints`: initialized list of footprint results (mostly `NULL`).

- `traceability`: list capturing version detection and mapping/removal
  logs.

## See also

[FADN2Footprint](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-class.md)

## Examples

``` r
data("mock_data", package = "FADN2Footprint")
data("dict_FADN", package = "FADN2Footprint")
my_FADN_data <- mock_data$fadn_fict[
  which(as.numeric(mock_data$fadn_fict$YEAR) >= 2017)[1], ,
  drop = FALSE
]

my_object <- data_4FADN2Footprint(
  df = my_FADN_data,
  var_dict = dict_FADN,
  id_cols = c("ID", "YEAR", "COUNTRY")
)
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

my_object
#> Error: object 'my_object' not found
```
