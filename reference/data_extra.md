# Extra reference tables and parameters used by FADN2Footprint

`data_extra` is an **internal** auxiliary database distributed with the
**FADN2Footprint** package. It is a *named list* of tables providing:

- crop, livestock and product mapping keys (FADN ↔ RICA ↔ other
  nomenclatures),

- French reference values for fertilization and pesticide indicators,

- grassland yields and feed intake / composition reference data,

- and default parameters for GHG and biodiversity-impact calculations.

## Usage

``` r
data_extra
```

## Format

A named list of reference tables:

- `country_names`:

  A data frame mapping various country codes.

- `French_FQS`:

  French Food Quality Schemes (FQS) lookup table used to link survey/FQS
  information to RICA variables. Source: Corre, T., Pomeon, T.,
  Regolo, J. (2023). *Méthode de sirétisation ODR.*

- `crops`:

  Crop mapping table used to harmonise crop codes and attach attributes
  needed for footprint calculations and reporting. Multiple values in
  mapping columns are pipe-delimited (`|`).

- `PKGC_N_ferti`:

  National average mineral and organic nitrogen fertilisation values
  (France), derived from PKGC 2017. Source: Ministère de l'Agriculture -
  SSP (2019). *Pratiques culturales sur les grandes cultures - 2017*.
  [doi:10.34724/CASD.56.3033.V1](https://doi.org/10.34724/CASD.56.3033.V1)

- `PKGC_N_ferti_org_thresholds`:

  Minimum/maximum thresholds for organic fertilisation (France),
  estimated from PKGC 2017. Source: Ministère de l'Agriculture - SSP
  (2019). *Pratiques culturales sur les grandes cultures - 2017*.
  [doi:10.34724/CASD.56.3033.V1](https://doi.org/10.34724/CASD.56.3033.V1)

- `IFT_ref`:

  Reference Treatment Frequency Index (IFT/TFI) averages (France), from
  PKGC 2017. Source: Ministère de l'Agriculture - SSP (2019). *Pratiques
  culturales sur les grandes cultures - 2017*.
  [doi:10.34724/CASD.56.3033.V1](https://doi.org/10.34724/CASD.56.3033.V1)

- `livestock`:

  Livestock mapping table and parameters used to harmonise livestock
  categories and connect them to IPCC reporting categories. Multiple
  values in mapping columns are pipe-delimited (`|`).

- `yield_SAA_Agreste_2020`:

  NUTS3-level average yields from the French annual agricultural
  statistics (SAA), for grasslands and forages, year 2020. Source:
  Agreste (2020). *Statistique agricole annuelle (SAA) - 2020 -
  Départements.*

- `Sailley_2021_feed_flows`:

  Estimated feed consumption by animal production sector in France in
  2015 (in \\\times 1000\\ t of DM85). Source: Sailley, M. et al.
  (2021). *Quantifier et segmenter les flux de matières premières
  utilisées en France par l’alimentation animale*. INRAE Productions
  Animales 34, 273–292.
  [doi:10.20870/productions-animales.2021.34.4.5396](https://doi.org/10.20870/productions-animales.2021.34.4.5396)

- `AROPAJ_France`:

  Total dry matter intake (DMI) for livestock categories used for
  feeding/allocation keys. Source: Jayet, P.-A. et al. (2023). *The
  European agro-economic model AROPAj (report)*. INRAE-PSAE.
  [doi:10.17180/nxw3-3537](https://doi.org/10.17180/nxw3-3537)

- `feed_table_all_as_DM`:

  Feed nutritional composition table expressed on a dry matter (DM)
  basis. Source: Tran, G. (2002). *Tables of composition and nutritional
  values of feed materials*. INRA/CIRAD/AFZ.

- `feed_table_all_as_fed`:

  Feed nutritional composition table on an as-fed basis, including dry
  matter percentage. Used for feed and crop-residue calculations.
  Source: Tran, G. (2002). *Tables of composition and nutritional values
  of feed materials*. INRA/CIRAD/AFZ.

- `output`:

  Mapping table for animal products aligning FADN product codes with
  species and the originating livestock category.

- `BVIAS_var_constant`:

  Constants used in the Biodiversity Value Impact model (BVIAS) to
  convert practices into biodiversity contributions. Source: Huet, S. et
  al. (2025). *Estimating Biodiversity Impact from Agricultural
  Statistics: An Application to Food Quality Schemes in France*. SSRN.
  [doi:10.2139/ssrn.5217233](https://doi.org/10.2139/ssrn.5217233)

- `BVIAS_var_weight`:

  Aggregation weights of agricultural practices used in the Biodiversity
  Value Impact model (BVIAS). Source: Huet, S. et al. (2025).
  *Estimating Biodiversity Impact from Agricultural Statistics: An
  Application to Food Quality Schemes in France*. SSRN.
  [doi:10.2139/ssrn.5217233](https://doi.org/10.2139/ssrn.5217233)

- `IPCC_default_values`:

  Default values used to estimate GHG emissions from managed soils and
  manure management. Sources include: Gavrilova, O. et al. (2019).
  Chapter 10 in the *2019 Refinement to the 2006 IPCC Guidelines for
  National Greenhouse Gas Inventories, Vol. 4 (AFOLU)*; and IPCC (2019),
  *Emissions from livestock and manure management* (2019 Refinement).

## Source

Built from `inst/ext_data/data_extra_*.csv`, according to:

- **French_FQS**: Corre, T., et al., 2023. Méthode de sirétisation ODR.

- **BVIAS_var_constant, BVIAS_var_weight**: Huet, S., Diallo, A.,
  Regolo, J., Ihasusta, A., Arnaud, L., Bellassen, V., 2025. Estimating
  Biodiversity Impact from Agricultural Statistics: An Application to
  Food Quality Schemes in France.
  [doi:10.2139/ssrn.5217233](https://doi.org/10.2139/ssrn.5217233) .

- **PKGC_N_ferti, PKGC_N_ferti_org_thresholds, IFT_ref**: Ministère De
  L’Agriculture - SSP, 2019. Pratiques culturales sur les grandes
  cultures - 2017.
  [doi:10.34724/CASD.56.3033.V1](https://doi.org/10.34724/CASD.56.3033.V1)
  .

- **yield_SAA_Agreste_2020**: Agreste, 2020. Statistique agricole
  annuelle (SAA).

- **Sailley_2021_feed_flows**: Sailley, M., et al., 2021. Quantifier et
  segmenter les flux de matières premières utilisées en France par
  l’alimentation animale. INRAE Productions Animales.
  [doi:10.20870/productions-animales.2021.34.4.5396](https://doi.org/10.20870/productions-animales.2021.34.4.5396)
  .

- **AROPAJ_France**: Jayet, P.-A., et al., 2023. The European
  agro-economic model AROPAj (report). INRAE-PSAE.
  [doi:10.17180/nxw3-3537](https://doi.org/10.17180/nxw3-3537) .

- **feed_table_all_as_DM, feed_table_all_as_fed**: Tran, G., 2002.
  Tables of composition and nutritional values of feed materials INRA
  CIRAD AFZ.

- **IPCC_default_values**: Gavrilova, O., et al., 2019. Chapter 10:
  Emissions from livestock and manure management. In: 2019 Refinement to
  the 2006 IPCC Guidelines for National Greenhouse Gas Inventories,
  Volume 4: AFOLU. and Hergoualc’h, K., et al., 2019. Chapter 11: N2O
  emissions from managed soils, and CO2 emissions from lime and urea
  application. In: 2019 Refinement to the 2006 IPCC Guidelines for
  National Greenhouse Gas Inventories, Volume 4: AFOLU.

internal

## Details

This dataset is intended for internal package use (lookups/parameters).
Its structure may evolve as mappings and parameter sources are extended.
The object is built from the CSV files in `inst/ext_data`.

## References

Corre, T., Pomeon, T., Regolo, J., (2023). *Méthode de sirétisation
ODR.*

Gavrilova, O., Leip, A., Dong, H., MacDonald, J.D., Gomez Bravo, C.A.,
Amon, B., et al. (2019). *Chapter 10: Emissions from livestock and
manure management*. In: *2019 Refinement to the 2006 IPCC Guidelines for
National Greenhouse Gas Inventories, Vol. 4 (AFOLU)*. IPCC.

Hergoualc’h, K., Akiyama, H., Bernoux, M., Chirinda, N., del Prado, A.,
Kasimir, Å., et al. (2019). *Chapter 11: N2O emissions from managed
soils, and CO2 emissions from lime and urea application*. In: *2019
Refinement to the 2006 IPCC Guidelines for National Greenhouse Gas
Inventories, Vol. 4 (AFOLU)*. IPCC.

Huet, S., Diallo, A., Regolo, J., Ihasusta, A., Arnaud, L., Bellassen,
V. (2025). Estimating Biodiversity Impact from Agricultural Statistics:
An Application to Food Quality Schemes in France.
[doi:10.2139/ssrn.5217233](https://doi.org/10.2139/ssrn.5217233)

Jayet, P.-A., et al. (2023). *The European agro-economic model AROPAj
(report)*. INRAE-PSAE.
[doi:10.17180/nxw3-3537](https://doi.org/10.17180/nxw3-3537)

Ministère de l’Agriculture - SSP (2019). *Pratiques culturales sur les
grandes cultures - 2017*. CASD.
[doi:10.34724/CASD.56.3033.V1](https://doi.org/10.34724/CASD.56.3033.V1)

Sailley, M., Cordier, C., Courtonne, J.-Y., Duflot, B., Cadudal, F.,
Perrot, C., Brion, A., Baumont, R. (2021). Quantifier et segmenter les
flux de matières premières utilisées en France par l’alimentation
animale. *INRAE Productions Animales*, 34, 273–292.
[doi:10.20870/productions-animales.2021.34.4.5396](https://doi.org/10.20870/productions-animales.2021.34.4.5396)

Tran, G. (2002). INRA / CIRAD / AFZ. *Tables of composition and
nutritional values of feed materials*.

## Examples

``` r
# Inspect available tables
names(data_extra)
#>  [1] "AROPAJ_France"               "BVIAS_var_constant"         
#>  [3] "BVIAS_var_weight"            "country_names"              
#>  [5] "crops"                       "feed_table_all_as_DM"       
#>  [7] "French_FQS"                  "IFT_ref"                    
#>  [9] "IPCC_default_values"         "livestock"                  
#> [11] "NZ_feed_DE"                  "output"                     
#> [13] "PKGC_N_ferti"                "PKGC_N_ferti_org"           
#> [15] "PKGC_N_ferti_org_thresholds" "Sailley_2021_feed_flows"    
#> [17] "yield_SAA_Agreste_2020"      "feed_table_all_as_fed"      

# Quick structure check
str(data_extra$crops)
#> 'data.frame':    121 obs. of  20 variables:
#>  $ FADN_code_letter       : chr  "CWHTC" "CWHTD" "CRYE" "CBRL" ...
#>  $ FADN_code_number       : chr  "10110" "10120" "10130" "10140" ...
#>  $ FADN_code_description  : chr  "Common wheat and spelt" "Durum wheat" "Rye" "Barley" ...
#>  $ land_use_type          : chr  "arable" "arable" "arable" "arable" ...
#>  $ RICA_code_number       : chr  "111" "112" "113" "114|115" ...
#>  $ product_name           : chr  "Ble_tendre" "Ble_dur" "Seigle" "Orge_de_printemps|Orge_d_hiver_et_escourgeon" ...
#>  $ comment_match_FADN_RICA: chr  "Direct match (soft wheat and spelt)" "Direct match" "Direct match" "Combine spring and winter barley" ...
#>  $ notes                  : chr  NA NA "pas de correspondance dans EPK, on fait un mélange des autres céréales" NA ...
#>  $ species                : chr  "cereal" "cereal" "cereal" "cereal" ...
#>  $ crop_family            : chr  "poaceae" "poaceae" "poaceae" "poaceae" ...
#>  $ TFI_crop_name          : chr  "Ble tendre" "Ble dur" "Ble tendre|Ble dur|Orge|Melange de cereales|Triticale" "Orge" ...
#>  $ justif_IFT             : chr  "same denomination" "same denomination" "average of other cereals" "same denomination" ...
#>  $ EPK_ferti_crop_name    : chr  "Ble_tendre" "Ble_dur" "Ble_tendre|Ble_dur|Orge|Triticale" "Orge" ...
#>  $ justif_EPK             : chr  "same denomination" "same denomination" "average of other cereals" "same denomination" ...
#>  $ feed_type              : chr  "feed_concent" "feed_concent" "feed_concent" "feed_concent" ...
#>  $ EUROSTAT_feedstuff     : chr  "fodder_wheat" "fodder_wheat" "fodder_wheat|barley|ground_barley|oats|maize|ground_maize|wheat_bran|cereal_straw" "barley|ground_barley" ...
#>  $ EUROSTAT_match_comment : chr  "Direct match" "Grouped with wheat" "Cereals average" "Direct + processed form" ...
#>  $ SAA_Agreste_2020       : chr  NA NA NA NA ...
#>  $ feed_tables            : chr  "Wheat,_soft" "Wheat,_durum" "Rye" "Barley" ...
#>  $ IPCC_default_values    : chr  "Winter Wheat|Spring Wheat|Wheat" "Winter Wheat|Spring Wheat|Wheat" "Rye" "Barley" ...
str(data_extra$livestock)
#> 'data.frame':    39 obs. of  17 variables:
#>  $ FADN_code_letter     : chr  "LANIMOTH" "LANIMOTH868" "LBEERABB" "LBEES" ...
#>  $ FADN_code_number     : chr  "900" "OTH" "OTH" "700" ...
#>  $ FADN_code_description: chr  "Other animals (chicks, deer, bison, fish and animals used for farm tourism)" "Other animals" "Rabbits, breeding females and other rabbits" "Bees" ...
#>  $ RICA_code_number     : chr  NA NA NA NA ...
#>  $ LIBELLE              : chr  NA NA NA NA ...
#>  $ livestock_unit_coef  : num  NA NA NA NA NA NA 0.4 0.7 0.7 0.8 ...
#>  $ species              : chr  "others" "others" "others" "others" ...
#>  $ IPCC_main_cat        : chr  NA NA NA NA ...
#>  $ IPCC_sub_cat         : chr  NA NA NA NA ...
#>  $ IPCC_mix_cat         : chr  NA NA NA NA ...
#>  $ Sailley_livestock    : chr  NA NA NA NA ...
#>  $ AROPAJ               : chr  NA NA NA NA ...
#>  $ Notes                : logi  NA NA NA NA NA NA ...
#>  $ UNFCCC_cat           : chr  NA NA NA NA ...
#>  $ rearing_stage        : chr  NA NA NA NA ...
#>  $ live_weight_kg       : num  NA NA NA NA NA NA 397 397 397 397 ...
#>  $ farm_workshop        : chr  NA NA NA NA ...
```
