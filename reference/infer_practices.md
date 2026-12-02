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
infer_practices(object = fadn_fict_obj)
#> We consider that crop productions are recorded as dry matter.
#> 1 observations have no livestock. They receive the average organic N input for farms that do not produce manure (see Methods).
#> 0 observations have not enough N excretion from their livestock. They receive the minimum organic N threshold as a standard value (see Methods).
#> 0 observations have too much N excretion from their livestock. They receive the maximum organic N threshold as a standard value (see Methods).
#> 0 observations have enough and not too much N excretion from their livestock. They spread the total N excreted from their livestock on-farm (see Methods).
#> 
#> Nitrogen fertilization variables are in ton of N ha-1.
#> Using cached values stored in object@practices$crops$N_ferti.
#> We consider that crop productions are recorded as dry matter.
#> We consider that crop productions are recorded as dry matter.
#> Using cached values stored in object@practices$herding$feed.
#> Using cached values stored in object@practices$herding$activities.
#> Using cached values stored in object@practices$herding$activities.
#> Using cached values stored in object@practices$herding$activities.
#> Using cached values stored in object@practices$herding$activities.
#> Using cached values stored in object@practices$herding$pseudoherd$animals.
#> An object of class "FADN2Footprint"
#> Slot "farm":
#>           ID YEAR COUNTRY NUTS1 NUTS2 NUTS3 ALTITUDE    SYS02 TF_SUBP4 TF14 TF8
#> 1 FARM_00002 2017     BEL   BE3  BE32 BE221 1.079391 86.40525     6150   60   1
#>   SIZC SE080    SE025 ORGANIC Country_ISO_3166_1_A3 country_name country_FADN
#> 1    7     0 30.52578   FALSE                   BEL      Belgium          BEL
#>   country_eu country_other_code
#> 1         BE               <NA>
#> 
#> Slot "crop":
#> # A tibble: 1 × 34
#>   ID         YEAR  COUNTRY FADN_code_letter   FCV   FUV   PRQ    SQ     SV    TA
#>   <chr>      <chr> <chr>   <chr>            <dbl> <dbl> <dbl> <dbl>  <dbl> <dbl>
#> 1 FARM_00002 2017  BEL     CWHTC                0  466.  62.6  70.7 10379.  8.23
#> # ℹ 24 more variables: TO <dbl>, CV <dbl>, ENTA <dbl>, OV <dbl>, IRTA <dbl>,
#> #   area_ha <dbl>, prod_t <dbl>, sales_t <dbl>, land_use_type <chr>,
#> #   species <chr>, yield <dbl>, NUTS1 <chr>, NUTS2 <chr>, NUTS3 <chr>,
#> #   default_forage_yield <lgl>, yield_ratio <dbl>, default_forage_prod <lgl>,
#> #   default_crop_yield <lgl>, default_crop_prod <lgl>,
#> #   default_sales_to_prod <lgl>, default_avrg_yield_crop <lgl>,
#> #   sum_area_ha <dbl>, sum_prod_t <dbl>, keep_sup5pc <lgl>
#> 
#> Slot "herd":
#> # A tibble: 3 × 44
#>   ID    YEAR  COUNTRY FADN_code_letter   ALU    AN    CN    CV   FCN   FCV   FUN
#>   <chr> <chr> <chr>   <chr>            <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>
#> 1 FARM… 2017  BEL     LBOV1_2F          0    0.748 0        0      0     0     0
#> 2 FARM… 2017  BEL     LBOV1             3.94 1.39  9.45  8031.     0     0     0
#> 3 FARM… 2017  BEL     LBOV2             0    0.802 0.806    0      0     0     0
#> # ℹ 33 more variables: FUV <dbl>, NO <dbl>, ON <dbl>, PI <dbl>, PN <dbl>,
#> #   PV <dbl>, SN <dbl>, SRN <dbl>, SRV <dbl>, SSN <dbl>, SSV <dbl>, SUN <dbl>,
#> #   SUV <dbl>, SV <dbl>, TO <dbl>, GSC <dbl>, OV <dbl>, RSC <dbl>, PV2 <dbl>,
#> #   SV2 <dbl>, livestock_unit_coef <dbl>, species <chr>, Qobs <dbl>,
#> #   NUTS2 <chr>, TF14 <chr>, Country_ISO_3166_1_A3 <chr>, share_SSN <dbl>,
#> #   share_SRN <dbl>, share_SSN_cat_country <dbl>, share_SRN_cat_country <dbl>,
#> #   share_SSN_cat <dbl>, share_SRN_cat <dbl>, complete_sales <lgl>
#> 
#> Slot "input":
#>           ID YEAR COUNTRY feed_purch_concent_graz feed_purch_rough_graz
#> 1 FARM_00002 2017     BEL                       0                     0
#>   feed_purch_concent_pigs feed_purch_concent_poultry N_min_ferti_Q_raw
#> 1                       0                          0          5.844299
#>   N_min_ferti_V pesticides_v diesel_v heating_fuels_v   elec_V
#> 1      15658.46     17529.86 3872.479               0 91.40226
#>   sales_contract_cattle sales_contract_sheepgoat sales_contract_pigs
#> 1                     0                        0                   0
#>   sales_contract_poultry diesel_l heating_fuels_l N_min_ferti_Q diesel_MJ
#> 1                      0 7648.151               0      5.844299  289864.9
#>   heating_fuels_MJ
#> 1                0
#> 
#> Slot "output":
#> $crop
#> # A tibble: 1 × 11
#>   ID        YEAR  COUNTRY FADN_code_letter output species prod_t sales_t sales_e
#>   <chr>     <chr> <chr>   <chr>            <chr>  <chr>    <dbl>   <dbl>   <dbl>
#> 1 FARM_000… 2017  BEL     CWHTC            crop   cereal    62.6    70.7  10379.
#> # ℹ 2 more variables: output_e <dbl>, yield <dbl>
#> 
#> $living_animals
#> # A tibble: 1 × 10
#>   ID      YEAR  COUNTRY FADN_code_letter output species prod_nb sales_nb sales_e
#>   <chr>   <chr> <chr>   <chr>            <chr>  <chr>     <dbl>    <dbl>   <dbl>
#> 1 FARM_0… 2017  BEL     LBOV2            livin… cattle  6.81e-5  6.81e-5       0
#> # ℹ 1 more variable: output_e <dbl>
#> 
#> $meat
#> # A tibble: 1 × 15
#>   ID       YEAR  COUNTRY FADN_code_letter output species sales_nb prod_t sales_t
#>   <chr>    <chr> <chr>   <chr>            <chr>  <chr>      <dbl>  <dbl>   <dbl>
#> 1 FARM_00… 2017  BEL     LBOV2            meat_… cattle      1.03  0.477   0.477
#> # ℹ 6 more variables: sales_e <dbl>, output_e <dbl>, yield_t_sales_nb <dbl>,
#> #   prop_sales_Qobs <dbl>, yield_t_Qobs <dbl>, yield_e_Qobs <dbl>
#> 
#> $other_herd_products
#> # A tibble: 0 × 13
#> # ℹ 13 variables: ID <chr>, YEAR <chr>, COUNTRY <chr>,
#> #   FADN_code_letter_output <chr>, output <chr>, species <chr>, prod_t <lgl>,
#> #   sales_t <dbl>, sales_e <dbl>, output_e <dbl>, FADN_code_letter <chr>,
#> #   Qobs <dbl>, yield <dbl>
#> 
#> 
#> Slot "landscape_metrics":
#> NULL
#> 
#> Slot "practices":
#> $crops
#> $crops$crop_diversity
#> # A tibble: 1 × 9
#>   ID    YEAR  COUNTRY land_use_type crop_nb_pLU Shannon R_Simpson crop_diversity
#>   <chr> <chr> <chr>   <chr>               <int>   <dbl>     <dbl>          <dbl>
#> 1 FARM… 2017  BEL     arable                  1       0         1              0
#> # ℹ 1 more variable: valid_practice <lgl>
#> 
#> $crops$N_ferti
#> # A tibble: 1 × 11
#>   ID        YEAR  COUNTRY ORGANIC FADN_code_letter area_ha N_min_ferti_Q N_ferti
#>   <chr>     <chr> <chr>   <lgl>   <chr>              <dbl>         <dbl>   <dbl>
#> 1 FARM_000… 2017  BEL     FALSE   CWHTC               8.23         5844.    719.
#> # ℹ 3 more variables: N_ferti_min <dbl>, N_ferti_org <dbl>,
#> #   valid_practice <lgl>
#> 
#> $crops$share_Nmin_ferti
#> # A tibble: 1 × 7
#>   ID      YEAR  COUNTRY ORGANIC FADN_code_letter share_Nmin_ferti valid_practice
#>   <chr>   <chr> <chr>   <lgl>   <chr>                       <dbl> <lgl>         
#> 1 FARM_0… 2017  BEL     FALSE   CWHTC                       0.987 TRUE          
#> 
#> $crops$pesticides
#> # A tibble: 1 × 8
#>   ID         YEAR  COUNTRY ORGANIC FADN_code_letter land_use_type pesticides
#>   <chr>      <chr> <chr>   <lgl>   <chr>            <chr>              <dbl>
#> 1 FARM_00002 2017  BEL     FALSE   CWHTC            arable             2129.
#> # ℹ 1 more variable: valid_practice <lgl>
#> 
#> $crops$tillage
#> # A tibble: 1 × 7
#>   ID         YEAR  COUNTRY FADN_code_letter land_use_type tillage valid_practice
#>   <chr>      <chr> <chr>   <chr>            <chr>           <dbl> <lgl>         
#> 1 FARM_00002 2017  BEL     CWHTC            arable           875. TRUE          
#> 
#> $crops$livestock_density
#>           ID YEAR COUNTRY MFA_ha grazing_LU livestock_density valid_practice
#> 1 FARM_00002 2017     BEL     NA   2.830374                 0           TRUE
#> 
#> $crops$hedge_density
#> NULL
#> 
#> $crops$mean_field_size
#> NULL
#> 
#> $crops$ground_cover
#> NULL
#> 
#> 
#> $herding
#> $herding$general
#> # A tibble: 0 × 39
#> # ℹ 39 variables: ID <chr>, YEAR <chr>, COUNTRY <chr>, FADN_code_letter <chr>,
#> #   prod_t_milk <lgl>, TF14 <chr>, SYS02 <dbl>, area_feed_produced <dbl>,
#> #   area_feed_purchased <dbl>, area_ha_perm_grass <dbl>,
#> #   area_ha_temp_grass <dbl>, cow_pop <dbl>, Qobs_LU <dbl>, MFA_ha <dbl>,
#> #   protein_crops_ha <dbl>, t_DM_feed_produced <dbl>,
#> #   t_DM_feed_purchased <dbl>, total_t_DM <dbl>, t_DM_fod_maize <dbl>,
#> #   t_DM_soy <dbl>, pseudofarm_area <dbl>, yield_l_pha_ps <dbl>, …
#> 
#> $herding$feed
#> $herding$feed$feed_produced
#> # A tibble: 0 × 14
#> # ℹ 14 variables: ID <chr>, YEAR <chr>, COUNTRY <chr>, FADN_code_letter <chr>,
#> #   FADN_code_feed <chr>, feed_type <chr>, Sailley_feed <chr>, yield <dbl>,
#> #   DM_t_livcat <dbl>, GE_MJ_livcat <dbl>, GE_kcal_livcat <dbl>,
#> #   CP_t_livcat <dbl>, Ash_t_livcat <dbl>, DE_pc <dbl>
#> 
#> $herding$feed$feed_purchased
#> # A tibble: 0 × 13
#> # ℹ 13 variables: ID <chr>, YEAR <chr>, COUNTRY <chr>, FADN_code_letter <chr>,
#> #   feed_type <chr>, Sailley_feed <chr>, yield <dbl>, DM_t_livcat <dbl>,
#> #   GE_MJ_livcat <dbl>, GE_kcal_livcat <dbl>, CP_t_livcat <dbl>,
#> #   Ash_t_livcat <dbl>, DE_pc <dbl>
#> 
#> $herding$feed$feed_intake
#> $herding$feed$feed_intake$detail
#> # A tibble: 0 × 28
#> # ℹ 28 variables: ID <chr>, YEAR <chr>, COUNTRY <chr>, FADN_code_letter <chr>,
#> #   FADN_code_feed <chr>, feed_type <chr>, Sailley_feed <chr>, yield <dbl>,
#> #   DM_t_livcat <dbl>, GE_MJ_livcat <dbl>, GE_kcal_livcat <dbl>,
#> #   CP_t_livcat <dbl>, Ash_t_livcat <dbl>, DE_pc <dbl>, feed_origin <chr>,
#> #   Qobs <dbl>, Qobs_milk <dbl>, Qobs_meat <dbl>, species <chr>,
#> #   Qobs_eggs <dbl>, prod_milk_t <lgl>, area_ha_livcat <dbl>, DM_t_anim <dbl>,
#> #   GE_MJ_anim <dbl>, GE_kcal_anim <dbl>, CP_t_anim <dbl>, Ash_t_anim <dbl>, …
#> 
#> $herding$feed$feed_intake$total
#> # A tibble: 0 × 14
#> # ℹ 14 variables: ID <chr>, YEAR <chr>, COUNTRY <chr>, FADN_code_letter <chr>,
#> #   species <chr>, Qobs <dbl>, Qobs_milk <dbl>, Qobs_meat <dbl>,
#> #   Qobs_eggs <dbl>, DE_pc <dbl>, GE_MJ_anim <dbl>, DM_t_anim <dbl>,
#> #   CP_p100 <dbl>, Ash_p100 <dbl>
#> 
#> 
#> 
#> $herding$N_excretion
#> $herding$N_excretion$cattle
#> # A tibble: 0 × 44
#> # ℹ 44 variables: ID <chr>, YEAR <chr>, COUNTRY <chr>, FADN_code_letter <chr>,
#> #   species <chr>, Qobs <dbl>, Qobs_milk <dbl>, Qobs_meat <dbl>,
#> #   Qobs_eggs <dbl>, DE_pc <dbl>, GE_MJ_anim <dbl>, DM_t_anim <dbl>,
#> #   CP_p100 <dbl>, Ash_p100 <dbl>, DM_kg_anim <dbl>, IPCC_mix_cat <chr>,
#> #   GE_grazed <dbl>, MILK <dbl>, GE_DMI_MJ_anim_day <dbl>,
#> #   Nin_DMI_kgN_anim_day <dbl>, Cfi <dbl>, Weight <dbl>, NE_m <dbl>, Ca <dbl>,
#> #   NE_a <dbl>, BW <dbl>, C <dbl>, MW <dbl>, WG <dbl>, NE_g <dbl>, …
#> 
#> $herding$N_excretion$swine
#> # A tibble: 0 × 19
#> # ℹ 19 variables: ID <chr>, YEAR <chr>, COUNTRY <chr>, FADN_code_letter <chr>,
#> #   species <chr>, Qobs <dbl>, Qobs_milk <dbl>, Qobs_meat <dbl>,
#> #   Qobs_eggs <dbl>, DE_pc <dbl>, GE_MJ_anim <dbl>, DM_t_anim <dbl>,
#> #   CP_p100 <dbl>, Ash_p100 <dbl>, DM_kg_anim <dbl>,
#> #   Nin_DMI_kgN_anim_day <dbl>, N_retention_frac <dbl>, Nex_kgN_anim_y <dbl>,
#> #   Nex_kgN_livcat_y <dbl>
#> 
#> $herding$N_excretion$poultry
#> # A tibble: 0 × 19
#> # ℹ 19 variables: ID <chr>, YEAR <chr>, COUNTRY <chr>, FADN_code_letter <chr>,
#> #   species <chr>, Qobs <dbl>, Qobs_milk <dbl>, Qobs_meat <dbl>,
#> #   Qobs_eggs <dbl>, DE_pc <dbl>, GE_MJ_anim <dbl>, DM_t_anim <dbl>,
#> #   CP_p100 <dbl>, Ash_p100 <dbl>, DM_kg_anim <dbl>,
#> #   Nin_DMI_kgN_anim_day <dbl>, N_retention_frac <dbl>, Nex_kgN_anim_y <dbl>,
#> #   Nex_kgN_livcat_y <dbl>
#> 
#> $herding$N_excretion$sheep
#> # A tibble: 0 × 19
#> # ℹ 19 variables: ID <chr>, YEAR <chr>, COUNTRY <chr>, FADN_code_letter <chr>,
#> #   species <chr>, Qobs <dbl>, Qobs_milk <dbl>, Qobs_meat <dbl>,
#> #   Qobs_eggs <dbl>, DE_pc <dbl>, GE_MJ_anim <dbl>, DM_t_anim <dbl>,
#> #   CP_p100 <dbl>, Ash_p100 <dbl>, DM_kg_anim <dbl>,
#> #   Nin_DMI_kgN_anim_day <dbl>, N_retention_frac <dbl>, Nex_kgN_anim_y <dbl>,
#> #   Nex_kgN_livcat_y <dbl>
#> 
#> $herding$N_excretion$goats
#> # A tibble: 0 × 19
#> # ℹ 19 variables: ID <chr>, YEAR <chr>, COUNTRY <chr>, FADN_code_letter <chr>,
#> #   species <chr>, Qobs <dbl>, Qobs_milk <dbl>, Qobs_meat <dbl>,
#> #   Qobs_eggs <dbl>, DE_pc <dbl>, GE_MJ_anim <dbl>, DM_t_anim <dbl>,
#> #   CP_p100 <dbl>, Ash_p100 <dbl>, DM_kg_anim <dbl>,
#> #   Nin_DMI_kgN_anim_day <dbl>, N_retention_frac <dbl>, Nex_kgN_anim_y <dbl>,
#> #   Nex_kgN_livcat_y <dbl>
#> 
#> 
#> $herding$rearing_parameters
#> $herding$rearing_parameters$cattle
#>           ID YEAR COUNTRY rt_LCOWDAIR rt_LCOWOTH rt_LBOV2 rt_LHEIFFAT
#> 1 FARM_00002 2017     BEL    3.518269     2.4402  0.28125   0.6666667
#>   rt_LBOV1_2M rt_LHEIFBRE rt_LBOV1_2F rt_LBOV1 t_1st_calve_heiffers
#> 1        0.25   0.6842105           1        1             2.684211
#>   offspring_cows rt_LBOV1_2F_fattening rt_LBOV1_2F_breeders t_1st_calve
#> 1      0.9339775              0.960731                    1    2.363988
#>   offspring_b rt_LBOV1_2F_fattening_rearing rt_LBOV1_2F_fattening_slaughter
#> 1    0.547346                     0.9497917                       0.9732143
#>   rt_LBOV1_2M_rearing rt_LBOV1_2M_slaughter rt_LBOV1_rearing rt_LBOV1_slaughter
#> 1          0.04761905             0.7217125                1          0.5709895
#> 
#> $herding$rearing_parameters$swine
#>           ID YEAR COUNTRY rt_LSOWBRE rt_LPIGOTH rt_LPIGFAT rt_LPIGLET
#> 1 FARM_00002 2017     BEL   2.252775          1  0.3053183  0.1796536
#>   offspring_LSOWBRE
#> 1          19.64066
#> 
#> $herding$rearing_parameters$poultry
#>           ID YEAR COUNTRY rt_LHENSLAY rt_LPLTRBROYL rt_LPLTROTH
#> 1 FARM_00002 2017     BEL    1.348008        0.1236   0.2235585
#> 
#> 
#> $herding$activities
#> # A tibble: 4 × 10
#>   ID         YEAR  COUNTRY FADN_code_letter  Qobs Qobs_milk Qobs_meat species
#>   <chr>      <chr> <chr>   <chr>            <dbl>     <dbl>     <dbl> <chr>  
#> 1 FARM_00002 2017  BEL     LBOV1_2F         0.374         0      0.37 cattle 
#> 2 FARM_00002 2017  BEL     LBOV1            5.62          0      5.62 cattle 
#> 3 FARM_00002 2017  BEL     LBOV2            0.401        NA      0.4  cattle 
#> 4 FARM_00002 2017  BEL     LBOV1_rearing    5.62          0      5.62 cattle 
#> # ℹ 2 more variables: Qobs_eggs <dbl>, prod_milk_t <lgl>
#> 
#> $herding$pseudoherd
#> $herding$pseudoherd$animals
#> # A tibble: 3 × 16
#>   ID         YEAR  COUNTRY FADN_code_letter  Qobs Qobs_milk Qobs_meat species
#>   <chr>      <chr> <chr>   <chr>            <dbl>     <dbl>     <dbl> <chr>  
#> 1 FARM_00002 2017  BEL     LBOV1_2F         0.374         0      0.37 cattle 
#> 2 FARM_00002 2017  BEL     LBOV1            5.62          0      5.62 cattle 
#> 3 FARM_00002 2017  BEL     LBOV2            0.401        NA      0.4  cattle 
#> # ℹ 8 more variables: Qobs_eggs <dbl>, prod_milk_t <lgl>, Qeq_milk <dbl>,
#> #   Q_max <chr>, Qeq_meat <dbl>, Qeq_eggs <dbl>, Qeq <dbl>, Qofffarm <dbl>
#> 
#> $herding$pseudoherd$output_off_farm
#> $herding$pseudoherd$output_off_farm$pseudoherd_output_meat
#> # A tibble: 0 × 10
#> # ℹ 10 variables: ID <chr>, YEAR <chr>, COUNTRY <chr>, FADN_code_letter <chr>,
#> #   output <chr>, species <chr>, sales_nb <dbl>, prod_t <dbl>, sales_t <dbl>,
#> #   sales_e <dbl>
#> 
#> $herding$pseudoherd$output_off_farm$pseudoherd_output_living_animals
#> # A tibble: 0 × 9
#> # ℹ 9 variables: ID <chr>, YEAR <chr>, COUNTRY <chr>, FADN_code_letter <chr>,
#> #   output <chr>, species <chr>, prod_nb <dbl>, sales_nb <dbl>, sales_e <dbl>
#> 
#> 
#> 
#> 
#> 
#> Slot "footprints":
#> $GHGE
#> NULL
#> 
#> $BVIAS
#> $BVIAS$model_parameters
#> $BVIAS$model_parameters$constants
#> NULL
#> 
#> $BVIAS$model_parameters$weights
#> NULL
#> 
#> 
#> $BVIAS$BVI_crops
#> NULL
#> 
#> $BVIAS$BVI_milk
#> NULL
#> 
#> $BVIAS$BVI_feed
#> NULL
#> 
#> 
#> $Water_pollution
#> NULL
#> 
#> 
#> Slot "traceability":
#> $id_cols
#> [1] "ID"      "YEAR"    "COUNTRY"
#> 
#> $version
#> [1] "var_common"
#> 
#> $columns
#> $columns$raw_colnames
#>    [1] "TF8"                     "COUNTRY"                
#>    [3] "IELE_V"                  "IFULS_V"                
#>    [5] "IGRFEDCNCTRPUR_V"        "IGRFEDCRSPUR_V"         
#>    [7] "IHFULS_V"                "IKUSE_Q"                
#>    [9] "INUSE_Q"                 "IPIGFEDPUR_V"           
#>   [11] "IPLTRFEDPUR_V"           "IPROT_V"                
#>   [13] "IPUSE_Q"                 "SE025"                  
#>   [15] "SE080"                   "SYS02"                  
#>   [17] "AASBIO_CV"               "AASBIO_CV_X"            
#>   [19] "AASBIO_DY_X"             "AASBIO_SUB"             
#>   [21] "ACCTYP"                  "ACIRCCAP_CV_X"          
#>   [23] "ACIRCCAP_OV_X"           "ACSHEQ_CV"              
#>   [25] "ACURASOTH_CV"            "AFRMBLD_AD"             
#>   [27] "AFRMBLD_CV"              "AFRMBLD_DY"             
#>   [29] "AFRMBLD_DY_X"            "AFRMBLD_IP"             
#>   [31] "AFRMBLD_SUB"             "AFRMBLD_SV"             
#>   [33] "AINTNTRAS_CV"            "AINTNTRAS_DY"           
#>   [35] "AINTNTRAS_SUB"           "AINTTRACQ_DY_X"         
#>   [37] "AINTTRACQ_IP_X"          "AINTTRACQ_OV_X"         
#>   [39] "AINTTRAS_CV"             "AINTTRAS_SUB"           
#>   [41] "AINVNTS_CV"              "AINVNTS_SUB"            
#>   [43] "ALNDAGR_CV"              "ALNDAGR_SUB"            
#>   [45] "ALNDAGR_SV"              "ALNDBLDRGT_DY_X"        
#>   [47] "ALNDBLDRGT_SV_X"         "ALNDFRSTST_CV"          
#>   [49] "ALNDFRSTST_DY_X"         "ALNDFRSTST_IP_X"        
#>   [51] "ALNDFRSTST_OV_X"         "ALNDFRSTST_SUB"         
#>   [53] "ALNDIMP_CV"              "ALNDIMP_CV_X"           
#>   [55] "ALNDIMP_DY"              "ALNDIMP_DY_X"           
#>   [57] "ALNDIMP_SUB"             "ALTITUDE"               
#>   [59] "AMCHQP_AD"               "AMCHQP_CV"              
#>   [61] "AMCHQP_DY"               "AMCHQP_DY_X"            
#>   [63] "AMCHQP_IP"               "AMCHQP_IP_X"            
#>   [65] "AMCHQP_OV_X"             "AMCHQP_SUB"             
#>   [67] "AMCHQP_SV_X"             "ANC"                    
#>   [69] "ANC3"                    "ANCURASOTH_AD"          
#>   [71] "ANCURASOTH_CV"           "ANCURASOTH_DY"          
#>   [73] "ANCURASOTH_SUB"          "ARECV_CV"               
#>   [75] "ATOTASST_DY_X"           "ATOTASST_IP_X"          
#>   [77] "ATOTASST_OV_X"           "CAPL_FCV"               
#>   [79] "CAPL_FUV"                "CAPL_PRQ"               
#>   [81] "CAPL_SQ"                 "CAPL_SV"                
#>   [83] "CAPL_TA"                 "CAPL_TO"                
#>   [85] "CARALNDSED_FCV"          "CARALNDSED_FUV"         
#>   [87] "CARALNDSED_PRQ"          "CARALNDSED_SQ"          
#>   [89] "CARALNDSED_SV"           "CARALNDSED_TA"          
#>   [91] "CARALNDSED_TO"           "CARAOTH_CV"             
#>   [93] "CARAOTH_ENTA"            "CARAOTH_FCV"            
#>   [95] "CARAOTH_FUV"             "CARAOTH_OV"             
#>   [97] "CARAOTH_PRQ"             "CARAOTH_SQ"             
#>   [99] "CARAOTH_SV"              "CARAOTH_TA"             
#>  [101] "CARAOTH_TO"              "CBERRY_FCV"             
#>  [103] "CBERRY_FUV"              "CBERRY_PRQ"             
#>  [105] "CBERRY_SQ"               "CBERRY_SV"              
#>  [107] "CBERRY_TA"               "CBERRY_TO"              
#>  [109] "CBRL_CV"                 "CBRL_ENTA"              
#>  [111] "CBRL_FCV"                "CBRL_FUV"               
#>  [113] "CBRL_IRFCV_X"            "CBRL_IRFUV_X"           
#>  [115] "CBRL_IRPRQ_X"            "CBRL_IRSV_X"            
#>  [117] "CBRL_IRTA"               "CBRL_IRTO_X"            
#>  [119] "CBRL_OV"                 "CBRL_PRQ"               
#>  [121] "CBRL_SQ"                 "CBRL_SV"                
#>  [123] "CBRL_TA"                 "CBRL_TO"                
#>  [125] "CBYOTH_CV"               "CBYOTH_FCV"             
#>  [127] "CBYOTH_FUV"              "CBYOTH_OV"              
#>  [129] "CBYOTH_PRQ"              "CBYOTH_SQ"              
#>  [131] "CBYOTH_SV"               "CBYOTH_TO"              
#>  [133] "CCEROTHNS_FCV_X"         "CCEROTHNS_FUV_X"        
#>  [135] "CCEROTHNS_IRFCV_X"       "CCEROTHNS_IRFUV_X"      
#>  [137] "CCEROTHNS_IRSV_X"        "CCEROTHNS_IRTA_X"       
#>  [139] "CCEROTHNS_IRTO_X"        "CCEROTHNS_PRQ_X"        
#>  [141] "CCEROTHNS_SV_X"          "CCEROTHNS_TO_X"         
#>  [143] "CCEROTHS_FCV_X"          "CCEROTHS_FUV_X"         
#>  [145] "CCEROTHS_PRQ_X"          "CCEROTHS_SV_X"          
#>  [147] "CCEROTHS_TO_X"           "CCEROTH_CV"             
#>  [149] "CCEROTH_FCV"             "CCEROTH_FUV"            
#>  [151] "CCEROTH_PRQ"             "CCEROTH_SQ"             
#>  [153] "CCEROTH_SV"              "CCEROTH_TA"             
#>  [155] "CCEROTH_TO"              "CCFL_FCV"               
#>  [157] "CCFL_FUV"                "CCFL_PRQ"               
#>  [159] "CCFL_SQ"                 "CCFL_SV"                
#>  [161] "CCFL_TA"                 "CCFL_TO"                
#>  [163] "CCITRFRUT_IRFCV_X"       "CCITRFRUT_IRSV_X"       
#>  [165] "CCITRFRUT_IRTA_X"        "CCITRFRUT_IRTO_X"       
#>  [167] "CCITROTH_CV"             "CCITROTH_FCV"           
#>  [169] "CCITROTH_OV"             "CCITROTH_PRQ"           
#>  [171] "CCITROTH_SQ"             "CCITROTH_SV"            
#>  [173] "CCITROTH_TA"             "CCITROTH_TO"            
#>  [175] "CCITRSML_CV"             "CCITRSML_FCV"           
#>  [177] "CCITRSML_FUV"            "CCITRSML_OV"            
#>  [179] "CCITRSML_PRQ"            "CCITRSML_SQ"            
#>  [181] "CCITRSML_SV"             "CCITRSML_TA"            
#>  [183] "CCITRSML_TO"             "CCOMPSCRP_SV"           
#>  [185] "CCOTN_CV"                "CCOTN_ENTA"             
#>  [187] "CCOTN_FCV"               "CCOTN_FUV"              
#>  [189] "CCOTN_OV"                "CCOTN_PRQ"              
#>  [191] "CCOTN_SQ"                "CCOTN_SV"               
#>  [193] "CCOTN_TA"                "CCOTN_TO"               
#>  [195] "CCRNSWT_CV"              "CCRNSWT_FCV"            
#>  [197] "CCRNSWT_FUV"             "CCRNSWT_OV"             
#>  [199] "CCRNSWT_PRQ"             "CCRNSWT_SQ"             
#>  [201] "CCRNSWT_SV"              "CCRNSWT_TA"             
#>  [203] "CCRNSWT_TO"              "CCRPBY_CV"              
#>  [205] "CCRPBY_FCV"              "CCRPBY_FUV"             
#>  [207] "CCRPBY_OV"               "CCRPBY_PRQ"             
#>  [209] "CCRPBY_SQ"               "CCRPBY_SV"              
#>  [211] "CCRPBY_TO"               "CCRPINDOTHEXFLHMP_FCV_X"
#>  [213] "CCRPINDOTHEXFLHMP_FUV_X" "CCRPINDOTHEXFLHMP_PRQ_X"
#>  [215] "CCRPINDOTHEXFLHMP_SV_X"  "CCRPINDOTHEXFLHMP_TO_X" 
#>  [217] "CCRPINDOTHEXSED_FCV_X"   "CCRPINDOTHEXSED_FUV_X"  
#>  [219] "CCRPINDOTHEXSED_IRFCV_X" "CCRPINDOTHEXSED_IRFUV_X"
#>  [221] "CCRPINDOTHEXSED_IRSV_X"  "CCRPINDOTHEXSED_IRTA_X" 
#>  [223] "CCRPINDOTHEXSED_IRTO_X"  "CCRPINDOTHEXSED_PRQ_X"  
#>  [225] "CCRPINDOTHEXSED_SV_X"    "CCRPINDOTHEXSED_TA_X"   
#>  [227] "CCRPINDOTHEXSED_TO_X"    "CCRPINDOTH_FCV"         
#>  [229] "CCRPINDOTH_FUV"          "CCRPINDOTH_PRQ"         
#>  [231] "CCRPINDOTH_SQ"           "CCRPINDOTH_SV"          
#>  [233] "CCRPINDOTH_TA"           "CCRPINDOTH_TO"          
#>  [235] "CCRPOILOTH_CV"           "CCRPOILOTH_ENTA"        
#>  [237] "CCRPOILOTH_FCV"          "CCRPOILOTH_FUV"         
#>  [239] "CCRPOILOTH_OV"           "CCRPOILOTH_PRQ"         
#>  [241] "CCRPOILOTH_SQ"           "CCRPOILOTH_SV"          
#>  [243] "CCRPOILOTH_TA"           "CCRPOILOTH_TO"          
#>  [245] "CCRPOIL_FCV_X"           "CCRPOIL_FUV_X"          
#>  [247] "CCRPOIL_IRFCV_X"         "CCRPOIL_IRFUV_X"        
#>  [249] "CCRPOIL_IRPRQ_X"         "CCRPOIL_IRSV_X"         
#>  [251] "CCRPOIL_IRTA_X"          "CCRPOIL_IRTO_X"         
#>  [253] "CCRPOIL_PRQ_X"           "CCRPOIL_SV_X"           
#>  [255] "CCRPOIL_TO_X"            "CCRPPERMOTH_CV"         
#>  [257] "CCRPPERMOTH_FCV"         "CCRPPERMOTH_FUV"        
#>  [259] "CCRPPERMOTH_OV"          "CCRPPERMOTH_PRQ_X"      
#>  [261] "CCRPPERMOTH_SV"          "CCRPPERMOTH_TO"         
#>  [263] "CCRPPROTOTH_CV"          "CCRPPROTOTH_ENTA"       
#>  [265] "CCRPPROTOTH_FCV"         "CCRPPROTOTH_FUV"        
#>  [267] "CCRPPROTOTH_OV"          "CCRPPROTOTH_PRQ"        
#>  [269] "CCRPPROTOTH_SQ"          "CCRPPROTOTH_SV"         
#>  [271] "CCRPPROTOTH_TA"          "CCRPPROTOTH_TO"         
#>  [273] "CCRPPROT_FCV_X"          "CCRPPROT_FUV_X"         
#>  [275] "CCRPPROT_PRQ_X"          "CCRPPROT_SV_X"          
#>  [277] "CCRPPROT_TA_X"           "CCRPPROT_TO_X"          
#>  [279] "CCRT_FCV"                "CCRT_FUV"               
#>  [281] "CCRT_PRQ"                "CCRT_SQ"                
#>  [283] "CCRT_SV"                 "CCRT_TA"                
#>  [285] "CCRT_TO"                 "CFLAX_CV"               
#>  [287] "CFLAX_FUV"               "CFLAX_OV"               
#>  [289] "CFLAX_PRQ"               "CFLAX_SQ"               
#>  [291] "CFLAX_SV"                "CFLAX_TA"               
#>  [293] "CFLAX_TO"                "CFLNDNOSUB_CV"          
#>  [295] "CFLNDNOSUB_FUV"          "CFLNDNOSUB_OV"          
#>  [297] "CFLNDNOSUB_SV"           "CFLNDNOSUB_TO"          
#>  [299] "CFLWB_CV"                "CFLWB_FCV"              
#>  [301] "CFLWB_FUV"               "CFLWB_OV"               
#>  [303] "CFLWB_PRQ_X"             "CFLWB_SV"               
#>  [305] "CFLWB_TO"                "CFLWCUT_CV"             
#>  [307] "CFLWCUT_FCV"             "CFLWCUT_FUV"            
#>  [309] "CFLWCUT_OV"              "CFLWCUT_PRQ_X"          
#>  [311] "CFLWCUT_SV"              "CFLWCUT_TO"             
#>  [313] "CFLWOUT_CV"              "CFLWOUT_FCV"            
#>  [315] "CFLWOUT_FUV"             "CFLWOUT_OV"             
#>  [317] "CFLWOUT_PRQ_X"           "CFLWOUT_SV"             
#>  [319] "CFLWOUT_TO"              "CFLWUG_CV"              
#>  [321] "CFLWUG_FCV"              "CFLWUG_FUV"             
#>  [323] "CFLWUG_OV"               "CFLWUG_PRQ_X"           
#>  [325] "CFLWUG_SV"               "CFLWUG_TO"              
#>  [327] "CFLW_CV"                 "CFLW_FCV"               
#>  [329] "CFLW_FUV"                "CFLW_OV"                
#>  [331] "CFLW_PRQ_X"              "CFLW_SV"                
#>  [333] "CFLW_TO"                 "CFODMZ_CV"              
#>  [335] "CFODMZ_ENTA"             "CFODMZ_FCV"             
#>  [337] "CFODMZ_FUV"              "CFODMZ_OV"              
#>  [339] "CFODMZ_PRQ"              "CFODMZ_SQ"              
#>  [341] "CFODMZ_SV"               "CFODMZ_TA"              
#>  [343] "CFODMZ_TO"               "CFODOTHPLT_FCV_X"       
#>  [345] "CFODOTHPLT_FUV_X"        "CFODOTHPLT_IRFCV_X"     
#>  [347] "CFODOTHPLT_IRFUV_X"      "CFODOTHPLT_IRPRQ_X"     
#>  [349] "CFODOTHPLT_IRSV_X"       "CFODOTHPLT_IRTO_X"      
#>  [351] "CFODOTHPLT_PRQ_X"        "CFODOTHPLT_SV_X"        
#>  [353] "CFODOTHPLT_TO_X"         "CFODOTH_FCV"            
#>  [355] "CFODOTH_FCV_X"           "CFODOTH_FUV"            
#>  [357] "CFODOTH_FUV_X"           "CFODOTH_PRQ"            
#>  [359] "CFODOTH_PRQ_X"           "CFODOTH_SQ"             
#>  [361] "CFODOTH_SV"              "CFODOTH_TA"             
#>  [363] "CFODOTH_TO"              "CFODOTH_TO_X"           
#>  [365] "CFODREC_FCV_X"           "CFODREC_FUV_X"          
#>  [367] "CFODREC_SV_X"            "CFODRTBR_CV"            
#>  [369] "CFODRTBR_ENTA"           "CFODRTBR_FCV"           
#>  [371] "CFODRTBR_FUV"            "CFODRTBR_OV"            
#>  [373] "CFODRTBR_PRQ"            "CFODRTBR_SQ"            
#>  [375] "CFODRTBR_SV"             "CFODRTBR_TA"            
#>  [377] "CFODRTBR_TO"             "CFRUTBER_FCV_X"         
#>  [379] "CFRUTBER_FUV_X"          "CFRUTBER_IRFCV_X"       
#>  [381] "CFRUTBER_IRFUV_X"        "CFRUTBER_IRPRQ_X"       
#>  [383] "CFRUTBER_IRSV_X"         "CFRUTBER_IRTA_X"        
#>  [385] "CFRUTBER_IRTO_X"         "CFRUTBER_PRQ_X"         
#>  [387] "CFRUTBER_SV_X"           "CFRUTBER_TA_X"          
#>  [389] "CFRUTBER_TO_X"           "CFRUTTMP_FCV"           
#>  [391] "CFRUTTMP_FUV"            "CFRUTTMP_PRQ"           
#>  [393] "CFRUTTMP_SQ"             "CFRUTTMP_SV"            
#>  [395] "CFRUTTMP_TA"             "CFRUTTMP_TO"            
#>  [397] "CFRUTTRPL_FCV"           "CFRUTTRPL_FCV_X"        
#>  [399] "CFRUTTRPL_FUV"           "CFRUTTRPL_FUV_X"        
#>  [401] "CFRUTTRPL_PRQ"           "CFRUTTRPL_PRQ_X"        
#>  [403] "CFRUTTRPL_SQ"            "CFRUTTRPL_SV"           
#>  [405] "CFRUTTRPL_TA"            "CFRUTTRPL_TO"           
#>  [407] "CGRLC_FCV"               "CGRLC_FUV"              
#>  [409] "CGRLC_PRQ"               "CGRLC_SQ"               
#>  [411] "CGRLC_SV"                "CGRLC_TA"               
#>  [413] "CGRLC_TO"                "CGRPTAB_CV"             
#>  [415] "CGRPTAB_FCV"             "CGRPTAB_FUV"            
#>  [417] "CGRPTAB_OV"              "CGRPTAB_PRQ"            
#>  [419] "CGRPTAB_SQ"              "CGRPTAB_SV"             
#>  [421] "CGRPTAB_TA"              "CGRPTAB_TO"             
#>  [423] "CGRPWINOTH_CV"           "CGRPWINOTH_FCV"         
#>  [425] "CGRPWINOTH_FUV"          "CGRPWINOTH_OV"          
#>  [427] "CGRPWINOTH_PRQ"          "CGRPWINOTH_SQ"          
#>  [429] "CGRPWINOTH_SV"           "CGRPWINOTH_TA"          
#>  [431] "CGRPWINOTH_TO"           "CGRPWINPDO_CV"          
#>  [433] "CGRPWINPDO_FCV"          "CGRPWINPDO_FUV"         
#>  [435] "CGRPWINPDO_OV"           "CGRPWINPDO_PRQ"         
#>  [437] "CGRPWINPDO_SQ"           "CGRPWINPDO_SV"          
#>  [439] "CGRPWINPDO_TA"           "CGRPWINPDO_TO"          
#>  [441] "CGRPWINPGI_CV"           "CGRPWINPGI_FCV"         
#>  [443] "CGRPWINPGI_FUV"          "CGRPWINPGI_OV"          
#>  [445] "CGRPWINPGI_PRQ"          "CGRPWINPGI_SQ"          
#>  [447] "CGRPWINPGI_SV"           "CGRPWINPGI_TA"          
#>  [449] "CGRPWINPGI_TO"           "CGRSNOUSESUB_FUV_X"     
#>  [451] "CGRSNOUSESUB_PRQ_X"      "CGRSNOUSESUB_SV_X"      
#>  [453] "CGRSNOUSESUB_TO_X"       "CGRSTMP_CV"             
#>  [455] "CGRSTMP_ENTA"            "CGRSTMP_FCV"            
#>  [457] "CGRSTMP_FUV"             "CGRSTMP_OV"             
#>  [459] "CGRSTMP_PRQ"             "CGRSTMP_SQ"             
#>  [461] "CGRSTMP_SV"              "CGRSTMP_TA"             
#>  [463] "CGRSTMP_TO"              "CGRSXRG_CV"             
#>  [465] "CGRSXRG_ENTA"            "CGRSXRG_FCV"            
#>  [467] "CGRSXRG_FUV"             "CGRSXRG_OV"             
#>  [469] "CGRSXRG_PRQ"             "CGRSXRG_SQ"             
#>  [471] "CGRSXRG_SV"              "CGRSXRG_TA"             
#>  [473] "CGRSXRG_TO"              "CHEMP_CV"               
#>  [475] "CHEMP_FCV"               "CHEMP_FUV"              
#>  [477] "CHEMP_OV"                "CHEMP_PRQ"              
#>  [479] "CHEMP_SQ"                "CHEMP_SV"               
#>  [481] "CHEMP_TA"                "CHEMP_TO"               
#>  [483] "CHOP_CV"                 "CHOP_FCV"               
#>  [485] "CHOP_FUV"                "CHOP_IRPRQ_X"           
#>  [487] "CHOP_IRSV_X"             "CHOP_IRTA"              
#>  [489] "CHOP_IRTO_X"             "CHOP_OV"                
#>  [491] "CHOP_PRQ"                "CHOP_SQ"                
#>  [493] "CHOP_SV"                 "CHOP_TA"                
#>  [495] "CHOP_TO"                 "CLEG_FCV"               
#>  [497] "CLEG_FUV"                "CLEG_PRQ"               
#>  [499] "CLEG_SQ"                 "CLEG_SV"                
#>  [501] "CLEG_TA"                 "CLEG_TO"                
#>  [503] "CLINSED_CV"              "CLINSED_FCV"            
#>  [505] "CLINSED_FUV"             "CLINSED_OV"             
#>  [507] "CLINSED_PRQ"             "CLINSED_SQ"             
#>  [509] "CLINSED_SV"              "CLINSED_TA"             
#>  [511] "CLINSED_TO"              "CLMON_CV"               
#>  [513] "CLMON_FCV"               "CLMON_FUV"              
#>  [515] "CLMON_OV"                "CLMON_PRQ"              
#>  [517] "CLMON_SQ"                "CLMON_SV"               
#>  [519] "CLMON_TA"                "CLMON_TO"               
#>  [521] "CLNDREADSOW_FUV_X"       "CLNDREADSOW_PRQ_X"      
#>  [523] "CLNDREADSOW_SV"          "CLNDREADSOW_SV_X"       
#>  [525] "CLNDREADSOW_TO_X"        "CLNTL_CV"               
#>  [527] "CLNTL_FCV"               "CLNTL_FUV"              
#>  [529] "CLNTL_OV"                "CLNTL_PRQ"              
#>  [531] "CLNTL_SQ"                "CLNTL_SV"               
#>  [533] "CLNTL_TA"                "CLNTL_TO"               
#>  [535] "CLTUCE_FCV"              "CLTUCE_FUV"             
#>  [537] "CLTUCE_PRQ"              "CLTUCE_SQ"              
#>  [539] "CLTUCE_SV"               "CLTUCE_TA"              
#>  [541] "CLTUCE_TO"               "CLUAA"                  
#>  [543] "CMEDIC_CV"               "CMEDIC_ENTA"            
#>  [545] "CMEDIC_FCV"              "CMEDIC_FUV"             
#>  [547] "CMEDIC_OV"               "CMEDIC_PRQ"             
#>  [549] "CMEDIC_SQ"               "CMEDIC_SV"              
#>  [551] "CMEDIC_TA"               "CMEDIC_TO"              
#>  [553] "CMELON_FCV"              "CMELON_FUV"             
#>  [555] "CMELON_PRQ"              "CMELON_SQ"              
#>  [557] "CMELON_SV"               "CMELON_TA"              
#>  [559] "CMELON_TO"               "CMUSH_CV"               
#>  [561] "CMUSH_FCV"               "CMUSH_FUV"              
#>  [563] "CMUSH_OV"                "CMUSH_PRQ"              
#>  [565] "CMUSH_SQ"                "CMUSH_SV"               
#>  [567] "CMUSH_TA"                "CMUSH_TO"               
#>  [569] "CMZ_CV"                  "CMZ_ENTA"               
#>  [571] "CMZ_FCV"                 "CMZ_FUV"                
#>  [573] "CMZ_IRFCV_X"             "CMZ_IRFUV_X"            
#>  [575] "CMZ_IRPRQ_X"             "CMZ_IRSV_X"             
#>  [577] "CMZ_IRTA"                "CMZ_IRTO_X"             
#>  [579] "CMZ_OV"                  "CMZ_PRQ"                
#>  [581] "CMZ_SQ"                  "CMZ_SV"                 
#>  [583] "CMZ_TA"                  "CMZ_TO"                 
#>  [585] "CNONPERFRU_FCV_X"        "CNONPERFRU_FUV_X"       
#>  [587] "CNONPERFRU_PRQ_X"        "CNONPERFRU_SV_X"        
#>  [589] "CNONPERFRU_TO_X"         "CNURS_CV"               
#>  [591] "CNURS_FCV"               "CNURS_FUV"              
#>  [593] "CNURS_OV"                "CNURS_PRQ_X"            
#>  [595] "CNURS_SQ"                "CNURS_SV"               
#>  [597] "CNURS_TO"                "CNUT_CV"                
#>  [599] "CNUT_FCV"                "CNUT_FUV"               
#>  [601] "CNUT_OV"                 "CNUT_PRQ"               
#>  [603] "CNUT_SQ"                 "CNUT_SV"                
#>  [605] "CNUT_TA"                 "CNUT_TO"                
#>  [607] "COAT_CV"                 "COAT_ENTA"              
#>  [609] "COAT_FCV"                "COAT_FUV"               
#>  [611] "COAT_OV"                 "COAT_PRQ"               
#>  [613] "COAT_SQ"                 "COAT_SV"                
#>  [615] "COAT_TA"                 "COAT_TO"                
#>  [617] "COLVBY_CV"               "COLVBY_FCV"             
#>  [619] "COLVBY_FUV"              "COLVBY_OV"              
#>  [621] "COLVBY_PRQ"              "COLVBY_SQ"              
#>  [623] "COLVBY_SV"               "COLVBY_TO"              
#>  [625] "COLVFR_CV"               "COLVFR_FCV"             
#>  [627] "COLVFR_FUV"              "COLVFR_OV"              
#>  [629] "COLVFR_PRQ"              "COLVFR_SQ"              
#>  [631] "COLVFR_SV"               "COLVFR_TA"              
#>  [633] "COLVFR_TO"               "COLVGROV_FCV_X"         
#>  [635] "COLVGROV_FUV_X"          "COLVGROV_PRQ_X"         
#>  [637] "COLVGROV_SV_X"           "COLVGROV_TA_X"          
#>  [639] "COLVGROV_TO_X"           "COLVOIL_CV"             
#>  [641] "COLVOIL_FCV"             "COLVOIL_FUV"            
#>  [643] "COLVOIL_OV"              "COLVOIL_PRQ"            
#>  [645] "COLVOIL_SQ"              "COLVOIL_SV"             
#>  [647] "COLVOIL_TA"              "COLVOIL_TO"             
#>  [649] "COLV_CV"                 "COLV_FCV"               
#>  [651] "COLV_FUV"                "COLV_OV"                
#>  [653] "COLV_PRQ"                "COLV_SQ"                
#>  [655] "COLV_SV"                 "COLV_TA"                
#>  [657] "COLV_TO"                 "CONION_FCV"             
#>  [659] "CONION_FUV"              "CONION_PRQ"             
#>  [661] "CONION_SQ"               "CONION_SV"              
#>  [663] "CONION_TA"               "CONION_TO"              
#>  [665] "CORANG_CV"               "CORANG_FCV"             
#>  [667] "CORANG_FUV"              "CORANG_OV"              
#>  [669] "CORANG_PRQ"              "CORANG_SQ"              
#>  [671] "CORANG_SV"               "CORANG_TA"              
#>  [673] "CORANG_TO"               "COTHAREAPROD_FCV_X"     
#>  [675] "COTHAREAPROD_FUV_X"      "COTHAREAPROD_SV_X"      
#>  [677] "COTHAREAPROD_TO_X"       "COTH_FCV"               
#>  [679] "COTH_FUV"                "COTH_SQ"                
#>  [681] "COTH_SV"                 "COTH_TO"                
#>  [683] "COWCHRST_FUV"            "COWCHRST_SV"            
#>  [685] "COWCHRST_TO"             "COWSHROT_FUV"           
#>  [687] "COWSHROT_SV"             "COWSHROT_TO"            
#>  [689] "CPEACH_FCV"              "CPEACH_FUV"             
#>  [691] "CPEACH_PRQ"              "CPEACH_SQ"              
#>  [693] "CPEACH_SV"               "CPEACH_TA"              
#>  [695] "CPEACH_TO"               "CPEAR_FCV"              
#>  [697] "CPEAR_FUV"               "CPEAR_PRQ"              
#>  [699] "CPEAR_SQ"                "CPEAR_SV"               
#>  [701] "CPEAR_TA"                "CPEAR_TO"               
#>  [703] "CPEA_CV"                 "CPEA_ENTA"              
#>  [705] "CPEA_FCV"                "CPEA_FUV"               
#>  [707] "CPEA_OV"                 "CPEA_PRQ"               
#>  [709] "CPEA_SQ"                 "CPEA_SV"                
#>  [711] "CPEA_TA"                 "CPEA_TO"                
#>  [713] "CPERMUG_CV"              "CPERMUG_FCV"            
#>  [715] "CPERMUG_FUV"             "CPERMUG_OV"             
#>  [717] "CPERMUG_PRQ_X"           "CPERMUG_SV"             
#>  [719] "CPERMUG_TO"              "CPOTOTH_CV"             
#>  [721] "CPOTOTH_ENTA"            "CPOTOTH_FCV"            
#>  [723] "CPOTOTH_FUV"             "CPOTOTH_OV"             
#>  [725] "CPOTOTH_PRQ"             "CPOTOTH_SQ"             
#>  [727] "CPOTOTH_SV"              "CPOTOTH_TA"             
#>  [729] "CPOTOTH_TO"              "CPOTST_FCV"             
#>  [731] "CPOTST_FUV"              "CPOTST_PRQ"             
#>  [733] "CPOTST_SQ"               "CPOTST_SV"              
#>  [735] "CPOTST_TA"               "CPOTST_TO"              
#>  [737] "CPOT_CV"                 "CPOT_ENTA"              
#>  [739] "CPOT_FCV"                "CPOT_FUV"               
#>  [741] "CPOT_IRFCV_X"            "CPOT_IRFUV_X"           
#>  [743] "CPOT_IRPRQ_X"            "CPOT_IRSV_X"            
#>  [745] "CPOT_IRTA"               "CPOT_IRTO_X"            
#>  [747] "CPOT_OV"                 "CPOT_PRQ"               
#>  [749] "CPOT_SQ"                 "CPOT_SV"                
#>  [751] "CPOT_TA"                 "CPOT_TO"                
#>  [753] "CRAISIN_CV"              "CRAISIN_FCV"            
#>  [755] "CRAISIN_OV"              "CRAISIN_PRQ"            
#>  [757] "CRAISIN_SQ"              "CRAISIN_SV"             
#>  [759] "CRAISIN_TA"              "CRAISIN_TO"             
#>  [761] "CRAPE_CV"                "CRAPE_ENTA"             
#>  [763] "CRAPE_FCV"               "CRAPE_FUV"              
#>  [765] "CRAPE_OV"                "CRAPE_PRQ"              
#>  [767] "CRAPE_SQ"                "CRAPE_SV"               
#>  [769] "CRAPE_TA"                "CRAPE_TO"               
#>  [771] "CRECCORR_SV_X"           "CRECOTH_FCV_X"          
#>  [773] "CRECOTH_FUV_X"           "CRECOTH_SV_X"           
#>  [775] "CRECOTH_TO_X"            "CRENTOUTLND_SV"         
#>  [777] "CRG_CV"                  "CRG_FCV"                
#>  [779] "CRG_FUV"                 "CRG_OV"                 
#>  [781] "CRG_PRQ"                 "CRG_SQ"                 
#>  [783] "CRG_SV"                  "CRG_TA"                 
#>  [785] "CRG_TO"                  "CRICE_CV"               
#>  [787] "CRICE_FCV"               "CRICE_FUV"              
#>  [789] "CRICE_IRFCV_X"           "CRICE_IRFUV_X"          
#>  [791] "CRICE_IRPRQ_X"           "CRICE_IRSV_X"           
#>  [793] "CRICE_IRTA"              "CRICE_IRTO_X"           
#>  [795] "CRICE_OV"                "CRICE_PRQ"              
#>  [797] "CRICE_SQ"                "CRICE_SV"               
#>  [799] "CRICE_TA"                "CRICE_TO"               
#>  [801] "CRYE_CV"                 "CRYE_ENTA"              
#>  [803] "CRYE_FCV"                "CRYE_FUV"               
#>  [805] "CRYE_OV"                 "CRYE_PRQ"               
#>  [807] "CRYE_SQ"                 "CRYE_SV"                
#>  [809] "CRYE_TA"                 "CRYE_TO"                
#>  [811] "CSEEDGRAS_FCV_X"         "CSEEDGRAS_FUV_X"        
#>  [813] "CSEEDGRAS_PRQ_X"         "CSEEDGRAS_SV_X"         
#>  [815] "CSEEDGRAS_TA_X"          "CSEEDGRAS_TO_X"         
#>  [817] "CSEEDSOTH_FCV_X"         "CSEEDSOTH_FUV_X"        
#>  [819] "CSEEDSOTH_PRQ_X"         "CSEEDSOTH_SV_X"         
#>  [821] "CSEEDSOTH_TO_X"          "CSILAGECEROTH_FUV_X"    
#>  [823] "CSILAGECEROTH_PRQ_X"     "CSILAGECEROTH_SV_X"     
#>  [825] "CSILAGECEROTH_TO_X"      "CSMLFRUTBER_FCV_X"      
#>  [827] "CSMLFRUTBER_FUV_X"       "CSMLFRUTBER_PRQ_X"      
#>  [829] "CSMLFRUTBER_SV_X"        "CSMLFRUTBER_TO_X"       
#>  [831] "CSNFL_CV"                "CSNFL_ENTA"             
#>  [833] "CSNFL_FCV"               "CSNFL_FUV"              
#>  [835] "CSNFL_OV"                "CSNFL_PRQ"              
#>  [837] "CSNFL_SQ"                "CSNFL_SV"               
#>  [839] "CSNFL_TA"                "CSNFL_TO"               
#>  [841] "CSOYA_CV"                "CSOYA_ENTA"             
#>  [843] "CSOYA_FCV"               "CSOYA_FUV"              
#>  [845] "CSOYA_OV"                "CSOYA_PRQ"              
#>  [847] "CSOYA_SQ"                "CSOYA_SV"               
#>  [849] "CSOYA_TA"                "CSOYA_TO"               
#>  [851] "CSTRBER_FCV"             "CSTRBER_FUV"            
#>  [853] "CSTRBER_PRQ"             "CSTRBER_SQ"             
#>  [855] "CSTRBER_SV"              "CSTRBER_TA"             
#>  [857] "CSTRBER_TO"              "CSTRW_CV"               
#>  [859] "CSTRW_FCV"               "CSTRW_FUV"              
#>  [861] "CSTRW_OV"                "CSTRW_PRQ"              
#>  [863] "CSTRW_SQ"                "CSTRW_SV"               
#>  [865] "CSTRW_TO"                "CSUGBTTOP_CV"           
#>  [867] "CSUGBTTOP_FUV"           "CSUGBTTOP_OV"           
#>  [869] "CSUGBTTOP_PRQ"           "CSUGBTTOP_SQ"           
#>  [871] "CSUGBTTOP_SV"            "CSUGBTTOP_TO"           
#>  [873] "CSUGBT_CV"               "CSUGBT_ENTA"            
#>  [875] "CSUGBT_FCV"              "CSUGBT_FUV"             
#>  [877] "CSUGBT_IRFCV_X"          "CSUGBT_IRFUV_X"         
#>  [879] "CSUGBT_IRPRQ_X"          "CSUGBT_IRSV_X"          
#>  [881] "CSUGBT_IRTA"             "CSUGBT_IRTO_X"          
#>  [883] "CSUGBT_OV"               "CSUGBT_PRQ"             
#>  [885] "CSUGBT_SQ"               "CSUGBT_SV"              
#>  [887] "CSUGBT_TA"               "CSUGBT_TO"              
#>  [889] "CSUGCN_CV"               "CSUGCN_FUV"             
#>  [891] "CSUGCN_OV"               "CSUGCN_PRQ"             
#>  [893] "CSUGCN_SQ"               "CSUGCN_SV"              
#>  [895] "CSUGCN_TA"               "CSUGCN_TO"              
#>  [897] "CTOBACBMAS_SV_X"         "CTOBACBMAS_TO_X"        
#>  [899] "CTOBACDKCUR_SV_X"        "CTOBACDKCUR_TO_X"       
#>  [901] "CTOBACFLCUR_FUV_X"       "CTOBACFLCUR_SV_X"       
#>  [903] "CTOBACFLCUR_TO_X"        "CTOBACKATR_SV_X"        
#>  [905] "CTOBACKATR_TO_X"         "CTOBACKBK_SV_X"         
#>  [907] "CTOBACKBK_TO_X"          "CTOBACLTCUR_SV_X"       
#>  [909] "CTOBACLTCUR_TO_X"        "CTOBAC_CV"              
#>  [911] "CTOBAC_FCV"              "CTOBAC_FUV"             
#>  [913] "CTOBAC_IRFUV_X"          "CTOBAC_IRPRQ_X"         
#>  [915] "CTOBAC_IRSV_X"           "CTOBAC_IRTA"            
#>  [917] "CTOBAC_IRTO_X"           "CTOBAC_OV"              
#>  [919] "CTOBAC_PRQ"              "CTOBAC_SQ"              
#>  [921] "CTOBAC_SV"               "CTOBAC_TA"              
#>  [923] "CTOBAC_TO"               "CTOMAT_CV"              
#>  [925] "CTOMAT_FCV"              "CTOMAT_FUV"             
#>  [927] "CTOMAT_OV"               "CTOMAT_PRQ"             
#>  [929] "CTOMAT_SQ"               "CTOMAT_SV"              
#>  [931] "CTOMAT_TA"               "CTOMAT_TO"              
#>  [933] "CTOTPROD_CV_X"           "CTOTPROD_FCV_X"         
#>  [935] "CTOTPROD_FUV_X"          "CTOTPROD_OV_X"          
#>  [937] "CTOTPROD_SV_X"           "CVEGLEG_FCV_X"          
#>  [939] "CVEGLEG_FUV_X"           "CVEGLEG_SV_X"           
#>  [941] "CVEGLEG_TO_X"            "CVEGMG_CV"              
#>  [943] "CVEGMG_FCV"              "CVEGMG_FUV"             
#>  [945] "CVEGMG_OV"               "CVEGMG_PRQ"             
#>  [947] "CVEGMG_SQ"               "CVEGMG_SV"              
#>  [949] "CVEGMG_TA"               "CVEGMG_TO"              
#>  [951] "CVEGOF_CV"               "CVEGOF_FCV"             
#>  [953] "CVEGOF_FUV"              "CVEGOF_IRFCV_X"         
#>  [955] "CVEGOF_IRFUV_X"          "CVEGOF_IRPRQ_X"         
#>  [957] "CVEGOF_IRSV_X"           "CVEGOF_IRTO_X"          
#>  [959] "CVEGOF_OV"               "CVEGOF_PRQ"             
#>  [961] "CVEGOF_SQ"               "CVEGOF_SV"              
#>  [963] "CVEGOF_TA"               "CVEGOF_TO"              
#>  [965] "CVEGOTHBRASS_FCV_X"      "CVEGOTHBRASS_FUV_X"     
#>  [967] "CVEGOTHBRASS_PRQ_X"      "CVEGOTHBRASS_SV_X"      
#>  [969] "CVEGOTHBRASS_TO_X"       "CVEGOTHFRU_FCV_X"       
#>  [971] "CVEGOTHFRU_FUV_X"        "CVEGOTHFRU_PRQ_X"       
#>  [973] "CVEGOTHFRU_SV_X"         "CVEGOTHFRU_TO_X"        
#>  [975] "CVEGOTHLEAF_FCV_X"       "CVEGOTHLEAF_FUV_X"      
#>  [977] "CVEGOTHLEAF_PRQ_X"       "CVEGOTHLEAF_SV_X"       
#>  [979] "CVEGOTHLEAF_TO_X"        "CVEGOTHROOT_FCV_X"      
#>  [981] "CVEGOTHROOT_FUV_X"       "CVEGOTHROOT_PRQ_X"      
#>  [983] "CVEGOTHROOT_SV_X"        "CVEGOTHROOT_TO_X"       
#>  [985] "CVEGOTH_FCV"             "CVEGOTH_FUV"            
#>  [987] "CVEGOTH_PRQ"             "CVEGOTH_SQ"             
#>  [989] "CVEGOTH_SV"              "CVEGOTH_TA"             
#>  [991] "CVEGOTH_TO"              "CVEGUG_CV"              
#>  [993] "CVEGUG_FCV"              "CVEGUG_FUV"             
#>  [995] "CVEGUG_OV"               "CVEGUG_PRQ"             
#>  [997] "CVEGUG_SQ"               "CVEGUG_SV"              
#>  [999] "CVEGUG_TA"               "CVEGUG_TO"              
#> [1001] "CVINBY_CV"               "CVINBY_FCV"             
#> [1003] "CVINBY_FUV"              "CVINBY_OV"              
#> [1005] "CVINBY_PRQ"              "CVINBY_SQ"              
#> [1007] "CVINBY_SV"               "CVINBY_TO"              
#> [1009] "CVINMISC_CV"             "CVINMISC_FCV"           
#> [1011] "CVINMISC_FUV"            "CVINMISC_OV"            
#> [1013] "CVINMISC_PRQ"            "CVINMISC_SQ"            
#> [1015] "CVINMISC_SV"             "CVINMISC_TO"            
#> [1017] "CVIN_FCV_X"              "CVIN_FUV_X"             
#> [1019] "CVIN_PRQ_X"              "CVIN_SV_X"              
#> [1021] "CVIN_TA_X"               "CVIN_TO_X"              
#> [1023] "CWDED_FCV"               "CWDED_FUV"              
#> [1025] "CWDED_SV"                "CWDED_TO"               
#> [1027] "CWHTC_CV"                "CWHTC_ENTA"             
#> [1029] "CWHTC_FCV"               "CWHTC_FUV"              
#> [1031] "CWHTC_IRFCV_X"           "CWHTC_IRFUV_X"          
#> [1033] "CWHTC_IRPRQ_X"           "CWHTC_IRSV_X"           
#> [1035] "CWHTC_IRTA"              "CWHTC_IRTO_X"           
#> [1037] "CWHTC_OV"                "CWHTC_PRQ"              
#> [1039] "CWHTC_SQ"                "CWHTC_SV"               
#> [1041] "CWHTC_TA"                "CWHTC_TO"               
#> [1043] "CWHTD_CV"                "CWHTD_FCV"              
#> [1045] "CWHTD_FUV"               "CWHTD_IRFCV_X"          
#> [1047] "CWHTD_IRFUV_X"           "CWHTD_IRPRQ_X"          
#> [1049] "CWHTD_IRSV_X"            "CWHTD_IRTA"             
#> [1051] "CWHTD_IRTO_X"            "CWHTD_OV"               
#> [1053] "CWHTD_PRQ"               "CWHTD_SQ"               
#> [1055] "CWHTD_SV"                "CWHTD_TA"               
#> [1057] "CWHTD_TO"                "CWINEOTH_CV"            
#> [1059] "CWINEOTH_FCV"            "CWINEOTH_FUV"           
#> [1061] "CWINEOTH_OV"             "CWINEOTH_PRQ"           
#> [1063] "CWINEOTH_SQ"             "CWINEOTH_SV"            
#> [1065] "CWINEOTH_TA"             "CWINEOTH_TO"            
#> [1067] "CWINEPDO_CV"             "CWINEPDO_FCV"           
#> [1069] "CWINEPDO_FUV"            "CWINEPDO_OV"            
#> [1071] "CWINEPDO_PRQ"            "CWINEPDO_SQ"            
#> [1073] "CWINEPDO_SV"             "CWINEPDO_TA"            
#> [1075] "CWINEPDO_TO"             "CWINEPGI_CV"            
#> [1077] "CWINEPGI_FCV"            "CWINEPGI_OV"            
#> [1079] "CWINEPGI_PRQ"            "CWINEPGI_SQ"            
#> [1081] "CWINEPGI_SV"             "CWINEPGI_TA"            
#> [1083] "CWINEPGI_TO"             "CYNG_CV"                
#> [1085] "CYNG_TO_X"               "DLNDBLDTTL_CV_X"        
#> [1087] "DLNDBLDTTL_OV_X"         "DLNDTTL_CV_X"           
#> [1089] "DLNDTTL_OV_X"            "DOTHTTL_CV_X"           
#> [1091] "DOTHTTL_OV_X"            "DTOTTTL_CV_X"           
#> [1093] "DTOTTTL_OV_X"            "GRAZDAYS"               
#> [1095] "IBUFDAIRPRS_V"           "ICAR_V"                 
#> [1097] "ICNTR_V"                 "ICOWDAIRPRS_V"          
#> [1099] "IGOATDAIRPRS_V"          "ILNDTAX_V"              
#> [1101] "IMAN_V"                  "IMEATPRS_V"             
#> [1103] "IOGAOTH_V"               "IOTHINS_AGR_V"          
#> [1105] "IOVHSOTH_V"              "IPIGFEDFPR_V"           
#> [1107] "ISHEPDAIRPRS_V"          "ITAX_V"                 
#> [1109] "IWATR_V"                 "LANIMOTH868_CN"         
#> [1111] "LANIMOTH868_CV"          "LANIMOTH868_OV"         
#> [1113] "LANIMOTH868_PI_X"        "LANIMOTH868_PN"         
#> [1115] "LANIMOTH868_PV"          "LANIMOTH868_RSC"        
#> [1117] "LANIMOTH868_SN"          "LANIMOTH868_SV"         
#> [1119] "LANIMOTH_FCV"            "LANIMOTH_FUV"           
#> [1121] "LANIMOTH_PI"             "LANIMOTH_TO"            
#> [1123] "LBEERABB_PV"             "LBEERABB_SV"            
#> [1125] "LBEERABB_TO"             "LBEES_CN"               
#> [1127] "LBEES_CV"                "LBEES_FCN"              
#> [1129] "LBEES_FCV"               "LBEES_FUN"              
#> [1131] "LBEES_FUV"               "LBEES_PI"               
#> [1133] "LBEES_PN"                "LBEES_PV"               
#> [1135] "LBEES_SN"                "LBEES_SV"               
#> [1137] "LBEES_TO"                "LBOV0_ALU_X"            
#> [1139] "LBOV0_CN_X"              "LBOV0_CV_X"             
#> [1141] "LBOV0_PI_X"              "LBOV0_PN_X"             
#> [1143] "LBOV0_PV_X"              "LBOV0_RSC_X"            
#> [1145] "LBOV0_SN_X"              "LBOV0_SV_X"             
#> [1147] "LBOV1_2F_ALU"            "LBOV1_2F_AN"            
#> [1149] "LBOV1_2F_CN"             "LBOV1_2F_CV"            
#> [1151] "LBOV1_2F_FCN"            "LBOV1_2F_FCV"           
#> [1153] "LBOV1_2F_FUN"            "LBOV1_2F_FUV"           
#> [1155] "LBOV1_2F_NO"             "LBOV1_2F_ON"            
#> [1157] "LBOV1_2F_PI"             "LBOV1_2F_PN"            
#> [1159] "LBOV1_2F_PV"             "LBOV1_2F_SN"            
#> [1161] "LBOV1_2F_SRN"            "LBOV1_2F_SRV"           
#> [1163] "LBOV1_2F_SSN"            "LBOV1_2F_SSV"           
#> [1165] "LBOV1_2F_SUN"            "LBOV1_2F_SUV"           
#> [1167] "LBOV1_2F_SV"             "LBOV1_2F_TO"            
#> [1169] "LBOV1_2M_ALU"            "LBOV1_2M_AN"            
#> [1171] "LBOV1_2M_CN"             "LBOV1_2M_CV"            
#> [1173] "LBOV1_2M_FCN"            "LBOV1_2M_FCV"           
#> [1175] "LBOV1_2M_FUN"            "LBOV1_2M_FUV"           
#> [1177] "LBOV1_2M_NO"             "LBOV1_2M_ON"            
#> [1179] "LBOV1_2M_PI"             "LBOV1_2M_PN"            
#> [1181] "LBOV1_2M_PV"             "LBOV1_2M_SN"            
#> [1183] "LBOV1_2M_SRN"            "LBOV1_2M_SRV"           
#> [1185] "LBOV1_2M_SSN"            "LBOV1_2M_SSV"           
#> [1187] "LBOV1_2M_SUN"            "LBOV1_2M_SUV"           
#> [1189] "LBOV1_2M_SV"             "LBOV1_2M_TO"            
#> [1191] "LBOV1_ALU"               "LBOV1_AN"               
#> [1193] "LBOV1_CN"                "LBOV1_CV"               
#> [1195] "LBOV1_FCN"               "LBOV1_FCV"              
#> [1197] "LBOV1_FUN"               "LBOV1_FUV"              
#> [1199] "LBOV1_GSC"               "LBOV1_NO"               
#> [1201] "LBOV1_ON"                "LBOV1_OV"               
#> [1203] "LBOV1_PI"                "LBOV1_PN"               
#> [1205] "LBOV1_PV"                "LBOV1_RSC"              
#> [1207] "LBOV1_SN"                "LBOV1_SRN"              
#> [1209] "LBOV1_SRV"               "LBOV1_SSN"              
#> [1211] "LBOV1_SSV"               "LBOV1_SUN"              
#> [1213] "LBOV1_SUV"               "LBOV1_SV"               
#> [1215] "LBOV1_TO"                "LBOV2_ALU"              
#> [1217] "LBOV2_AN"                "LBOV2_CN"               
#> [1219] "LBOV2_CV"                "LBOV2_FCN"              
#> [1221] "LBOV2_FCV"               "LBOV2_FUN"              
#> [1223] "LBOV2_FUV"               "LBOV2_ON"               
#> [1225] "LBOV2_PI"                "LBOV2_PN"               
#> [1227] "LBOV2_PV"                "LBOV2_SN"               
#> [1229] "LBOV2_SRN"               "LBOV2_SRV"              
#> [1231] "LBOV2_SSN"               "LBOV2_SSV"              
#> [1233] "LBOV2_SUN"               "LBOV2_SUV"              
#> [1235] "LBOV2_SV"                "LBOV2_TO"               
#> [1237] "LBOVFAT_ALU_X"           "LBOVFAT_AN_X"           
#> [1239] "LBOVFAT_CN_X"            "LBOVFAT_CV_X"           
#> [1241] "LBOVFAT_GSC_X"           "LBOVFAT_PI_X"           
#> [1243] "LBOVFAT_RSC_X"           "LBOV_NO"                
#> [1245] "LBOV_PV"                 "LBOV_SV"                
#> [1247] "LBOV_TO"                 "LBUFDAIRPRS_FCN"        
#> [1249] "LBUFDAIRPRS_FCV"         "LBUFDAIRPRS_FUN"        
#> [1251] "LBUFDAIRPRS_FUV"         "LBUFDAIRPRS_PI"         
#> [1253] "LBUFDAIRPRS_PN"          "LBUFDAIRPRS_PV"         
#> [1255] "LBUFDAIRPRS_SN"          "LBUFDAIRPRS_SSN"        
#> [1257] "LBUFDAIRPRS_SSV"         "LBUFDAIRPRS_SUN"        
#> [1259] "LBUFDAIRPRS_SUV"         "LBUFDAIRPRS_SV"         
#> [1261] "LBUFDAIRPRS_TO"          "LCOWBUFDAIR_ALU_X"      
#> [1263] "LCOWBUFDAIR_AN_X"        "LCOWBUFDAIR_CN_X"       
#> [1265] "LCOWBUFDAIR_CV_X"        "LCOWBUFDAIR_PI_X"       
#> [1267] "LCOWBUFDAIR_PN_X"        "LCOWBUFDAIR_PV_X"       
#> [1269] "LCOWBUFDAIR_RSC_X"       "LCOWBUFDAIR_SN_X"       
#> [1271] "LCOWBUFDAIR_SV_X"        "LCOWCUL_ALU_X"          
#> [1273] "LCOWCUL_AN_X"            "LCOWCUL_CN_X"           
#> [1275] "LCOWCUL_CV_X"            "LCOWCUL_ON_X"           
#> [1277] "LCOWCUL_OV_X"            "LCOWCUL_PI_X"           
#> [1279] "LCOWCUL_PN_X"            "LCOWCUL_PV_X"           
#> [1281] "LCOWCUL_SN_X"            "LCOWCUL_SV_X"           
#> [1283] "LCOWDAIR_ALU"            "LCOWDAIR_AN"            
#> [1285] "LCOWDAIR_FCN"            "LCOWDAIR_FCV"           
#> [1287] "LCOWDAIR_FUN"            "LCOWDAIR_FUV"           
#> [1289] "LCOWDAIR_NO"             "LCOWDAIR_PI"            
#> [1291] "LCOWDAIR_PN"             "LCOWDAIR_PV"            
#> [1293] "LCOWDAIR_SN"             "LCOWDAIR_SRN"           
#> [1295] "LCOWDAIR_SRV"            "LCOWDAIR_SSN"           
#> [1297] "LCOWDAIR_SSV"            "LCOWDAIR_SUN"           
#> [1299] "LCOWDAIR_SUV"            "LCOWDAIR_SV"            
#> [1301] "LCOWDAIR_TO"             "LCOWOTH_ALU"            
#> [1303] "LCOWOTH_CN"              "LCOWOTH_CV"             
#> [1305] "LCOWOTH_FCN"             "LCOWOTH_FCV"            
#> [1307] "LCOWOTH_FUN"             "LCOWOTH_FUV"            
#> [1309] "LCOWOTH_ON"              "LCOWOTH_PI"             
#> [1311] "LCOWOTH_PN"              "LCOWOTH_PV"             
#> [1313] "LCOWOTH_SN"              "LCOWOTH_SRN"            
#> [1315] "LCOWOTH_SRV"             "LCOWOTH_SSN"            
#> [1317] "LCOWOTH_SSV"             "LCOWOTH_SUN"            
#> [1319] "LCOWOTH_SUV"             "LCOWOTH_SV"             
#> [1321] "LCOWOTH_TO"              "LEGAL"                  
#> [1323] "LEQD_ALU"                "LEQD_FCN"               
#> [1325] "LEQD_FCV"                "LEQD_FUN"               
#> [1327] "LEQD_FUV"                "LEQD_PI"                
#> [1329] "LEQD_PN"                 "LEQD_PV"                
#> [1331] "LEQD_PV2"                "LEQD_SN"                
#> [1333] "LEQD_SRN"                "LEQD_SRV"               
#> [1335] "LEQD_SSN"                "LEQD_SSV"               
#> [1337] "LEQD_SUN"                "LEQD_SUV"               
#> [1339] "LEQD_SV"                 "LEQD_SV2"               
#> [1341] "LEQD_TO"                 "LEVLIAB"                
#> [1343] "LEWEBRE_ALU"             "LEWEBRE_AN"             
#> [1345] "LEWEBRE_CN"              "LEWEBRE_CV"             
#> [1347] "LEWEBRE_FCN"             "LEWEBRE_FCV"            
#> [1349] "LEWEBRE_FUN"             "LEWEBRE_FUV"            
#> [1351] "LEWEBRE_NO"              "LEWEBRE_ON"             
#> [1353] "LEWEBRE_PI"              "LEWEBRE_PN"             
#> [1355] "LEWEBRE_PV"              "LEWEBRE_SN"             
#> [1357] "LEWEBRE_SRN"             "LEWEBRE_SRV"            
#> [1359] "LEWEBRE_SSN"             "LEWEBRE_SSV"            
#> [1361] "LEWEBRE_SUN"             "LEWEBRE_SUV"            
#> [1363] "LEWEBRE_SV"              "LEWEBRE_TO"             
#> [1365] "LFA"                     "LGOATBREED_PV"          
#> [1367] "LGOATBREED_SV"           "LGOATBREED_TO"          
#> [1369] "LGOATBRE_ALU"            "LGOATBRE_AN"            
#> [1371] "LGOATBRE_CN"             "LGOATBRE_CV"            
#> [1373] "LGOATBRE_FCN"            "LGOATBRE_FCV"           
#> [1375] "LGOATBRE_FUN"            "LGOATBRE_FUV"           
#> [1377] "LGOATBRE_NO"             "LGOATBRE_ON"            
#> [1379] "LGOATBRE_PI"             "LGOATBRE_PN"            
#> [1381] "LGOATBRE_PV"             "LGOATBRE_SN"            
#> [1383] "LGOATBRE_SRN"            "LGOATBRE_SRV"           
#> [1385] "LGOATBRE_SSN"            "LGOATBRE_SSV"           
#> [1387] "LGOATBRE_SUN"            "LGOATBRE_SUV"           
#> [1389] "LGOATBRE_SV"             "LGOATBRE_TO"            
#> [1391] "LGOATOTH_ALU"            "LGOATOTH_CN"            
#> [1393] "LGOATOTH_CV"             "LGOATOTH_FCN"           
#> [1395] "LGOATOTH_FCV"            "LGOATOTH_FUN"           
#> [1397] "LGOATOTH_FUV"            "LGOATOTH_ON"            
#> [1399] "LGOATOTH_PI"             "LGOATOTH_PN"            
#> [1401] "LGOATOTH_PV"             "LGOATOTH_SN"            
#> [1403] "LGOATOTH_SRN"            "LGOATOTH_SRV"           
#> [1405] "LGOATOTH_SSN"            "LGOATOTH_SSV"           
#> [1407] "LGOATOTH_SUN"            "LGOATOTH_SUV"           
#> [1409] "LGOATOTH_SV"             "LGOATOTH_TO"            
#> [1411] "LGRPANIM_NO"             "LGRPANIM_PV"            
#> [1413] "LGRPANIM_SV"             "LGRPANIM_TO"            
#> [1415] "LHEIFBRE_ALU"            "LHEIFBRE_AN"            
#> [1417] "LHEIFBRE_CN"             "LHEIFBRE_CV"            
#> [1419] "LHEIFBRE_FCN"            "LHEIFBRE_FCV"           
#> [1421] "LHEIFBRE_FUN"            "LHEIFBRE_FUV"           
#> [1423] "LHEIFBRE_NO"             "LHEIFBRE_ON"            
#> [1425] "LHEIFBRE_PI"             "LHEIFBRE_PN"            
#> [1427] "LHEIFBRE_PV"             "LHEIFBRE_SN"            
#> [1429] "LHEIFBRE_SRN"            "LHEIFBRE_SRV"           
#> [1431] "LHEIFBRE_SUN"            "LHEIFBRE_SUV"           
#> [1433] "LHEIFBRE_SV"             "LHEIFBRE_TO"            
#> [1435] "LHEIFFAT_ALU"            "LHEIFFAT_AN"            
#> [1437] "LHEIFFAT_CN"             "LHEIFFAT_CV"            
#> [1439] "LHEIFFAT_FCN"            "LHEIFFAT_FCV"           
#> [1441] "LHEIFFAT_FUN"            "LHEIFFAT_FUV"           
#> [1443] "LHEIFFAT_NO"             "LHEIFFAT_ON"            
#> [1445] "LHEIFFAT_PI"             "LHEIFFAT_PN"            
#> [1447] "LHEIFFAT_PV"             "LHEIFFAT_SN"            
#> [1449] "LHEIFFAT_SSN"            "LHEIFFAT_SSV"           
#> [1451] "LHEIFFAT_SUN"            "LHEIFFAT_SUV"           
#> [1453] "LHEIFFAT_SV"             "LHEIFFAT_TO"            
#> [1455] "LHENSLAY_ALU"            "LHENSLAY_CN"            
#> [1457] "LHENSLAY_CV"             "LHENSLAY_FCN"           
#> [1459] "LHENSLAY_FCV"            "LHENSLAY_FUN"           
#> [1461] "LHENSLAY_FUV"            "LHENSLAY_ON"            
#> [1463] "LHENSLAY_PI"             "LHENSLAY_PN"            
#> [1465] "LHENSLAY_PV"             "LHENSLAY_SN"            
#> [1467] "LHENSLAY_SRN"            "LHENSLAY_SRV"           
#> [1469] "LHENSLAY_SSN"            "LHENSLAY_SSV"           
#> [1471] "LHENSLAY_SUN"            "LHENSLAY_SUV"           
#> [1473] "LHENSLAY_SV"             "LHENSLAY_TO"            
#> [1475] "LPIGFAT_ALU"             "LPIGFAT_CN"             
#> [1477] "LPIGFAT_CV"              "LPIGFAT_FCN"            
#> [1479] "LPIGFAT_FCV"             "LPIGFAT_FUN"            
#> [1481] "LPIGFAT_FUV"             "LPIGFAT_ON"             
#> [1483] "LPIGFAT_PI"              "LPIGFAT_PN"             
#> [1485] "LPIGFAT_PV"              "LPIGFAT_SN"             
#> [1487] "LPIGFAT_SRN"             "LPIGFAT_SRV"            
#> [1489] "LPIGFAT_SSN"             "LPIGFAT_SSV"            
#> [1491] "LPIGFAT_SUN"             "LPIGFAT_SUV"            
#> [1493] "LPIGFAT_SV"              "LPIGFAT_TO"             
#> [1495] "LPIGLET_ALU"             "LPIGLET_CN"             
#> [1497] "LPIGLET_CV"              "LPIGLET_FCN"            
#> [1499] "LPIGLET_FCV"             "LPIGLET_FUN"            
#> [1501] "LPIGLET_FUV"             "LPIGLET_ON"             
#> [1503] "LPIGLET_PI"              "LPIGLET_PN"             
#> [1505] "LPIGLET_PV"              "LPIGLET_SN"             
#> [1507] "LPIGLET_SRN"             "LPIGLET_SRV"            
#> [1509] "LPIGLET_SSN"             "LPIGLET_SSV"            
#> [1511] "LPIGLET_SUN"             "LPIGLET_SUV"            
#> [1513] "LPIGLET_SV"              "LPIGLET_TO"             
#> [1515] "LPIGOTH_ALU"             "LPIGOTH_CN"             
#> [1517] "LPIGOTH_CV"              "LPIGOTH_FCN"            
#> [1519] "LPIGOTH_FCV"             "LPIGOTH_FUN"            
#> [1521] "LPIGOTH_FUV"             "LPIGOTH_ON"             
#> [1523] "LPIGOTH_PI"              "LPIGOTH_PN"             
#> [1525] "LPIGOTH_PV"              "LPIGOTH_SN"             
#> [1527] "LPIGOTH_SRN"             "LPIGOTH_SRV"            
#> [1529] "LPIGOTH_SSN"             "LPIGOTH_SSV"            
#> [1531] "LPIGOTH_SUN"             "LPIGOTH_SUV"            
#> [1533] "LPIGOTH_SV"              "LPIGOTH_TO"             
#> [1535] "LPIG_PV"                 "LPIG_SV"                
#> [1537] "LPIG_TO"                 "LPLTRBROYL_ALU"         
#> [1539] "LPLTRBROYL_CN"           "LPLTRBROYL_CV"          
#> [1541] "LPLTRBROYL_FCN"          "LPLTRBROYL_FCV"         
#> [1543] "LPLTRBROYL_FUN"          "LPLTRBROYL_FUV"         
#> [1545] "LPLTRBROYL_ON"           "LPLTRBROYL_PI"          
#> [1547] "LPLTRBROYL_PN"           "LPLTRBROYL_PV"          
#> [1549] "LPLTRBROYL_SN"           "LPLTRBROYL_SRN"         
#> [1551] "LPLTRBROYL_SRV"          "LPLTRBROYL_SSN"         
#> [1553] "LPLTRBROYL_SSV"          "LPLTRBROYL_SUN"         
#> [1555] "LPLTRBROYL_SUV"          "LPLTRBROYL_SV"          
#> [1557] "LPLTRBROYL_TO"           "LPLTROTH_ALU"           
#> [1559] "LPLTROTH_CN"             "LPLTROTH_CV"            
#> [1561] "LPLTROTH_FCN"            "LPLTROTH_FCV"           
#> [1563] "LPLTROTH_FUN"            "LPLTROTH_FUV"           
#> [1565] "LPLTROTH_ON"             "LPLTROTH_PI"            
#> [1567] "LPLTROTH_PN"             "LPLTROTH_PV"            
#> [1569] "LPLTROTH_SN"             "LPLTROTH_SRN"           
#> [1571] "LPLTROTH_SRV"            "LPLTROTH_SSN"           
#> [1573] "LPLTROTH_SSV"            "LPLTROTH_SUN"           
#> [1575] "LPLTROTH_SUV"            "LPLTROTH_SV"            
#> [1577] "LPLTROTH_TO"             "LPLTR_PV"               
#> [1579] "LPLTR_SV"                "LPLTR_TO"               
#> [1581] "LRABBRE_ALU"             "LRABBRE_CN"             
#> [1583] "LRABBRE_CV"              "LRABBRE_FCN"            
#> [1585] "LRABBRE_FCV"             "LRABBRE_FUN"            
#> [1587] "LRABBRE_FUV"             "LRABBRE_ON"             
#> [1589] "LRABBRE_PI"              "LRABBRE_PN"             
#> [1591] "LRABBRE_PV"              "LRABBRE_SN"             
#> [1593] "LRABBRE_SRN"             "LRABBRE_SRV"            
#> [1595] "LRABBRE_SSN"             "LRABBRE_SSV"            
#> [1597] "LRABBRE_SUN"             "LRABBRE_SUV"            
#> [1599] "LRABBRE_SV"              "LRABBRE_TO"             
#> [1601] "LRABOTH_ALU"             "LRABOTH_FCN"            
#> [1603] "LRABOTH_FCV"             "LRABOTH_FUN"            
#> [1605] "LRABOTH_FUV"             "LRABOTH_PI"             
#> [1607] "LRABOTH_PN"              "LRABOTH_PV"             
#> [1609] "LRABOTH_SN"              "LRABOTH_SRN"            
#> [1611] "LRABOTH_SRV"             "LRABOTH_SSN"            
#> [1613] "LRABOTH_SSV"             "LRABOTH_SUN"            
#> [1615] "LRABOTH_SUV"             "LRABOTH_SV"             
#> [1617] "LRABOTH_TO"              "LSHEEPEWE_NO"           
#> [1619] "LSHEEPEWE_PV"            "LSHEEPEWE_SV"           
#> [1621] "LSHEEPEWE_TO"            "LSHEPOTH_ALU"           
#> [1623] "LSHEPOTH_AN"             "LSHEPOTH_CN"            
#> [1625] "LSHEPOTH_CV"             "LSHEPOTH_FCN"           
#> [1627] "LSHEPOTH_FCV"            "LSHEPOTH_FUN"           
#> [1629] "LSHEPOTH_FUV"            "LSHEPOTH_NO"            
#> [1631] "LSHEPOTH_ON"             "LSHEPOTH_PI"            
#> [1633] "LSHEPOTH_PN"             "LSHEPOTH_PV"            
#> [1635] "LSHEPOTH_SN"             "LSHEPOTH_SRN"           
#> [1637] "LSHEPOTH_SRV"            "LSHEPOTH_SSN"           
#> [1639] "LSHEPOTH_SSV"            "LSHEPOTH_SUN"           
#> [1641] "LSHEPOTH_SUV"            "LSHEPOTH_SV"            
#> [1643] "LSHEPOTH_TO"             "LSOWBRE_ALU"            
#> [1645] "LSOWBRE_CN"              "LSOWBRE_CV"             
#> [1647] "LSOWBRE_FCN"             "LSOWBRE_FCV"            
#> [1649] "LSOWBRE_FUN"             "LSOWBRE_FUV"            
#> [1651] "LSOWBRE_ON"              "LSOWBRE_PI"             
#> [1653] "LSOWBRE_PN"              "LSOWBRE_PV"             
#> [1655] "LSOWBRE_SN"              "LSOWBRE_SRN"            
#> [1657] "LSOWBRE_SRV"             "LSOWBRE_SSN"            
#> [1659] "LSOWBRE_SSV"             "LSOWBRE_SUN"            
#> [1661] "LSOWBRE_SUV"             "LSOWBRE_SV"             
#> [1663] "LSOWBRE_TO"              "LTOTANIM_ALU"           
#> [1665] "NAT2000"                 "OANIMOTHPRS_FCV"        
#> [1667] "OANIMOTHPRS_FUV"         "OANIMOTHPRS_SV"         
#> [1669] "OANIMOTHPRS_TO"          "OBUFDAIRPRS_FCV"        
#> [1671] "OBUFDAIRPRS_PRQ"         "OBUFDAIRPRS_SV"         
#> [1673] "OBUFDAIRPRS_TO"          "OCNTWRK_FCV_X"          
#> [1675] "OCNTWRK_SV"              "OCNTWRK_TO_X"           
#> [1677] "OCOWDAIRPRS_FCV"         "OCOWDAIRPRS_FUV"        
#> [1679] "OCOWDAIRPRS_PRQ"         "OCOWDAIRPRS_SV"         
#> [1681] "OCOWDAIRPRS_TO"          "OCRPPRS_CV"             
#> [1683] "OCRPPRS_FCV"             "OCRPPRS_FUV"            
#> [1685] "OCRPPRS_OV"              "OCRPPRS_PRQ_X"          
#> [1687] "OCRPPRS_SV"              "OCRPPRS_TO"             
#> [1689] "ODAIRPRS_FCV_X"          "ODAIRPRS_FUV_X"         
#> [1691] "ODAIRPRS_PRQ_X"          "ODAIRPRS_SV_X"          
#> [1693] "ODAIRPRS_TO_X"           "OFRSTOTH_FCV_X"         
#> [1695] "OFRSTOTH_FUV_X"          "OFRSTOTH_SV_X"          
#> [1697] "OFRSTOTH_TO_X"           "OFRSTPRS_FCV"           
#> [1699] "OFRSTPRS_FUV"            "OFRSTPRS_SV"            
#> [1701] "OFRSTPRS_TO"             "OFRSTTIMBFEL_FCV_X"     
#> [1703] "OFRSTTIMBFEL_FUV_X"      "OFRSTTIMBFEL_PRQ_X"     
#> [1705] "OFRSTTIMBFEL_SV_X"       "OFRSTTIMBFEL_TO_X"      
#> [1707] "OFRSTTIMBSTD_SV_X"       "OFRSTTIMBSTD_TO_X"      
#> [1709] "OGASHARE"                "OGOATDAIRPRS_CV"        
#> [1711] "OGOATDAIRPRS_FCV"        "OGOATDAIRPRS_FUV"       
#> [1713] "OGOATDAIRPRS_OV"         "OGOATDAIRPRS_PRQ"       
#> [1715] "OGOATDAIRPRS_SV"         "OGOATDAIRPRS_TO"        
#> [1717] "OINTLQD_SV_X"            "ONRGPRD_SV"             
#> [1719] "OOGAOTH_FCV"             "OOGAOTH_FUV"            
#> [1721] "OOGAOTH_SV"              "OOGAOTH_TO"             
#> [1723] "ORGANIC"                 "OSHEPDAIRPRS_CV"        
#> [1725] "OSHEPDAIRPRS_FCV"        "OSHEPDAIRPRS_FUV"       
#> [1727] "OSHEPDAIRPRS_OV"         "OSHEPDAIRPRS_PRQ"       
#> [1729] "OSHEPDAIRPRS_SV"         "OSHEPDAIRPRS_TO"        
#> [1731] "OTRISM_SV"               "OTRISM_TO_X"            
#> [1733] "PANIMPRDOTH_FCV"         "PANIMPRDOTH_FCV_X"      
#> [1735] "PANIMPRDOTH_FUV"         "PANIMPRDOTH_FUV_X"      
#> [1737] "PANIMPRDOTH_SV"          "PANIMPRDOTH_SV_X"       
#> [1739] "PANIMPRDOTH_TO"          "PANIMPRDOTH_TO_X"       
#> [1741] "PANIMSERVOTH_SV"         "PANIMSERVOTH_TO"        
#> [1743] "PCNTRANIMOTH_SV"         "PCNTRANIMOTH_TO"        
#> [1745] "PCNTRANIMOTH_TO_X"       "PCNTRCATL_SV"           
#> [1747] "PCNTRCATL_TO"            "PCNTRCATL_TO_X"         
#> [1749] "PCNTRPIG_SV"             "PCNTRPIG_TO"            
#> [1751] "PCNTRPIG_TO_X"           "PCNTRPLTR_SV"           
#> [1753] "PCNTRPLTR_TO"            "PCNTRPLTR_TO_X"         
#> [1755] "PCNTRRG_FCV_X"           "PCNTRRG_SV"             
#> [1757] "PCNTRRG_TO"              "PCNTRRG_TO_X"           
#> [1759] "PCNTRSHEPGOAT_SV"        "PCNTRSHEPGOAT_TO"       
#> [1761] "PCNTRSHEPGOAT_TO_X"      "PEGGC_FCQ"              
#> [1763] "PEGGC_FCV"               "PEGGC_FUQ"              
#> [1765] "PEGGC_FUV"               "PEGGC_PRQ"              
#> [1767] "PEGGC_SQ"                "PEGGC_SV"               
#> [1769] "PEGGC_TO"                "PEGGHENS_FCV_X"         
#> [1771] "PEGGHENS_FUV_X"          "PEGGHENS_PRQ_X"         
#> [1773] "PEGGHENS_SV_X"           "PEGGHENS_TO_X"          
#> [1775] "PEGGH_FUQ"               "PEGGH_FUV"              
#> [1777] "PEGGH_PRQ"               "PEGGH_SQ"               
#> [1779] "PEGGH_SV"                "PEGGH_TO"               
#> [1781] "PHONEY_CV"               "PHONEY_FCQ"             
#> [1783] "PHONEY_FCV"              "PHONEY_FUQ"             
#> [1785] "PHONEY_FUV"              "PHONEY_OV"              
#> [1787] "PHONEY_PRQ"              "PHONEY_SQ"              
#> [1789] "PHONEY_SV"               "PHONEY_TO"              
#> [1791] "PMAN_SV"                 "PMAN_TO"                
#> [1793] "PMLKBUF_FCQ"             "PMLKBUF_FCV"            
#> [1795] "PMLKBUF_FUQ"             "PMLKBUF_FUV"            
#> [1797] "PMLKBUF_PRQ"             "PMLKBUF_SQ"             
#> [1799] "PMLKBUF_SV"              "PMLKBUF_TO"             
#> [1801] "PMLKCOWBUF_FCV_X"        "PMLKCOWBUF_FUV_X"       
#> [1803] "PMLKCOWBUF_PRQ_X"        "PMLKCOWBUF_SV_X"        
#> [1805] "PMLKCOWBUF_TO_X"         "PMLKCOW_FCQ"            
#> [1807] "PMLKCOW_FCV"             "PMLKCOW_FUQ"            
#> [1809] "PMLKCOW_FUV"             "PMLKCOW_PRQ"            
#> [1811] "PMLKCOW_SQ"              "PMLKCOW_SV"             
#> [1813] "PMLKCOW_TO"              "PMLKGOAT_CV"            
#> [1815] "PMLKGOAT_FCQ"            "PMLKGOAT_FCV"           
#> [1817] "PMLKGOAT_FUQ"            "PMLKGOAT_FUV"           
#> [1819] "PMLKGOAT_OV"             "PMLKGOAT_PRQ"           
#> [1821] "PMLKGOAT_SQ"             "PMLKGOAT_SV"            
#> [1823] "PMLKGOAT_TO"             "PMLKSHEP_CV"            
#> [1825] "PMLKSHEP_FCQ"            "PMLKSHEP_FCV"           
#> [1827] "PMLKSHEP_FUQ"            "PMLKSHEP_FUV"           
#> [1829] "PMLKSHEP_OV"             "PMLKSHEP_PRQ"           
#> [1831] "PMLKSHEP_SQ"             "PMLKSHEP_SV"            
#> [1833] "PMLKSHEP_TO"             "PWOOL_CV"               
#> [1835] "PWOOL_FCQ"               "PWOOL_FCV"              
#> [1837] "PWOOL_FUQ"               "PWOOL_FUV"              
#> [1839] "PWOOL_OV"                "PWOOL_PRQ"              
#> [1841] "PWOOL_SQ"                "PWOOL_SV"               
#> [1843] "PWOOL_TO"                "QAMMO_CV_X"             
#> [1845] "QENTSPLOWQ_CV"           "QEWEGOATPRMOWQ_CV"      
#> [1847] "QEWEGOATPRMOWQ_OV"       "QEWEGOATPRMOWQ_PQ"      
#> [1849] "QEWEGOATPRMOWQ_Q"        "QEWEGOATPRMTX_V"        
#> [1851] "QMANORGOWQ_CV"           "QMANORGOWQ_OV"          
#> [1853] "QMANORGOWQ_PQ"           "QMANORGOWQ_Q"           
#> [1855] "QMANORGOWQ_SQ"           "QMANORGRTIN_P"          
#> [1857] "QMANORGRTIN_Q"           "QMANORGRTOT_Q"          
#> [1859] "QMANORGRTOT_R"           "QMANORG_DY_X"           
#> [1861] "QMLKOWQ_CV"              "QMLKOWQ_OV"             
#> [1863] "QMLKOWQ_SQ"              "QMLKRTOT_Q"             
#> [1865] "QMLKRTOT_R"              "QPOTST_CV_X"            
#> [1867] "QSCOWPRMOWQ_CV"          "QSCOWPRMOWQ_OV"         
#> [1869] "QSCOWPRMOWQ_SQ"          "QSCOWPRMRTOT_R"         
#> [1871] "QSPSSPLOWQ_CV_X"         "QSPSXSPLOWQ_CV"         
#> [1873] "QSUGBTOWQ_CV"            "QSUGBTOWQ_OV"           
#> [1875] "QSUGBTOWQ_PQ"            "QSUGBTOWQ_Q"            
#> [1877] "QSUGBTOWQ_SQ"            "QSUGBTRTOT_Q"           
#> [1879] "QSUGBTRTOT_R"            "QTOBAC_CV_X"            
#> [1881] "REGION"                  "SA68ANIMOTHSUB_V"       
#> [1883] "SA68BEFSECSUB_1_V"       "SA68BEFSECSUB_V"        
#> [1885] "SA68COSTSUB_V"           "SA68CRPOTHSUB_V"        
#> [1887] "SA68DAIRSECSUB_V"        "SA68OTHXCOSTSUB_V"      
#> [1889] "SA68RICESECSUB_V"        "SA68SHEPGTSECSUB_1_V"   
#> [1891] "SA68SHEPGTSECSUB_V"      "SADVICE_X"              
#> [1893] "SAEAWSUB_2_V"            "SAEAWSUB_3_V"           
#> [1895] "SAEAWSUB_V"              "SAGRPRCTCLIMENVSUBGR_T" 
#> [1897] "SCATTLE_X"               "SCOUARABLE_X"           
#> [1899] "SCOUSHEEPGOAT_X"         "SCOWDAIRYCULL_X"        
#> [1901] "SCRPCATCH_N"             "SDAIRSUB_V"             
#> [1903] "SEFASUBGR_N"             "SEFASUBGR_T"            
#> [1905] "SN2000SUB_2_V"           "SN2000SUB_V"            
#> [1907] "SNFC_N"                  "SNHNDMNTSUB_2_V"        
#> [1909] "SNHNDMNTSUB_V"           "SNO1K2KSUB_V"           
#> [1911] "SOGACOSTSUB_V"           "SOTHANIMDUST_X"         
#> [1913] "SPERMGRSN2000_T"         "SPERMGRSNON2000_T"      
#> [1915] "SSAPS_1_V"               "SSAPS_V"                
#> [1917] "SSAREAPAY_X"             "SSCOWPRMADD_V"          
#> [1919] "SSPAY_X"                 "SSPSN_1_V"              
#> [1921] "SSPSN_N_X"               "SSPSN_V"                
#> [1923] "SSPSSETASD_N_X"          "SSPSSETASD_V_X"         
#> [1925] "SSPSTOT_N_X"             "SSPSTOT_V_X"            
#> [1927] "SWHEATD_X"               "TF_PART3"               
#> [1929] "UAAOWNED"                "UAARENTED"              
#> [1931] "UAASHARED"               "VMASYS_C"               
#> [1933] "VSAL_X"                  "WATDIR"                 
#> [1935] "WPCCA_P"                 "WPCCA_W1"               
#> [1937] "WPCCA_Y1"                "WPRM_W1_TOT"            
#> [1939] "WPRM_Y1_TOT"             "WUCCA_P"                
#> [1941] "WUCCA_W1"                "WUCCA_Y1"               
#> [1943] "WUCCA_Y2"                "WURHM_W1_TOT"           
#> [1945] "WURHM_Y1_TOT"            "WURHNM_W1_TOT"          
#> [1947] "WURHNM_Y1_TOT"           "WURHOAM_P_1"            
#> [1949] "WURHOAM_P_2"             "WURHOAM_P_3"            
#> [1951] "WURHOAM_P_4"             "WURHOAM_P_5"            
#> [1953] "WURHOAM_W1_1"            "WURHOAM_W1_2"           
#> [1955] "WURHOAM_W1_3"            "WURHOAM_W1_4"           
#> [1957] "WURHOAM_W1_5"            "WURHOAM_Y1_1"           
#> [1959] "WURHOAM_Y1_2"            "WURHOAM_Y1_3"           
#> [1961] "WURHOAM_Y1_4"            "WURHOAM_Y1_5"           
#> [1963] "WURMNH_W1_TOT"           "WURMNH_Y1_TOT"          
#> [1965] "SE295"                   "NUTS1"                  
#> [1967] "NUTS2"                   "NUTS3"                  
#> [1969] "SIZC"                    "SIZC_CLU"               
#> [1971] "STRUCTF"                 "TF"                     
#> [1973] "TF14"                    "TF_GEN1"                
#> [1975] "TF_PRIN2"                "TF_SUBP4"               
#> [1977] "ID"                      "YEAR"                   
#> 
#> $columns$columns_with_zeros
#> NULL
#> 
#> $columns$trace_map
#> NULL
#> 
#> $columns$dropped_common
#> NULL
#> 
#> $columns$unmatched_user_var
#> NULL
#> 
#> $columns$columns_removed
#>   [1] "AASBIO_CV"            "AASBIO_CV_X"          "AASBIO_DY_X"         
#>   [4] "AASBIO_SUB"           "ACIRCCAP_CV_X"        "ACIRCCAP_OV_X"       
#>   [7] "ACSHEQ_CV"            "AFRMBLD_DY"           "AFRMBLD_DY_X"        
#>  [10] "AFRMBLD_IP"           "AFRMBLD_SUB"          "AFRMBLD_SV"          
#>  [13] "AINTNTRAS_SUB"        "AINTTRACQ_DY_X"       "AINTTRACQ_IP_X"      
#>  [16] "AINTTRACQ_OV_X"       "AINTTRAS_SUB"         "AINVNTS_SUB"         
#>  [19] "ALNDAGR_SUB"          "ALNDAGR_SV"           "ALNDBLDRGT_DY_X"     
#>  [22] "ALNDBLDRGT_SV_X"      "ALNDFRSTST_CV"        "ALNDFRSTST_DY_X"     
#>  [25] "ALNDFRSTST_IP_X"      "ALNDFRSTST_OV_X"      "ALNDFRSTST_SUB"      
#>  [28] "ALNDIMP_CV_X"         "ALNDIMP_DY_X"         "ALNDIMP_SUB"         
#>  [31] "AMCHQP_DY_X"          "AMCHQP_IP_X"          "AMCHQP_OV_X"         
#>  [34] "AMCHQP_SV_X"          "ANCURASOTH_AD"        "ANCURASOTH_CV"       
#>  [37] "ANCURASOTH_DY"        "ANCURASOTH_SUB"       "ATOTASST_DY_X"       
#>  [40] "ATOTASST_IP_X"        "ATOTASST_OV_X"        "IOGAOTH_V"           
#>  [43] "OANIMOTHPRS_FCV"      "OANIMOTHPRS_FUV"      "OANIMOTHPRS_SV"      
#>  [46] "OANIMOTHPRS_TO"       "OBUFDAIRPRS_FCV"      "OBUFDAIRPRS_PRQ"     
#>  [49] "OBUFDAIRPRS_SV"       "OBUFDAIRPRS_TO"       "OCNTWRK_FCV_X"       
#>  [52] "OCNTWRK_SV"           "OCNTWRK_TO_X"         "OCOWDAIRPRS_FCV"     
#>  [55] "OCOWDAIRPRS_FUV"      "OCOWDAIRPRS_PRQ"      "OCOWDAIRPRS_SV"      
#>  [58] "OCOWDAIRPRS_TO"       "OCRPPRS_CV"           "OCRPPRS_FCV"         
#>  [61] "OCRPPRS_FUV"          "OCRPPRS_OV"           "OCRPPRS_PRQ_X"       
#>  [64] "OCRPPRS_SV"           "OCRPPRS_TO"           "ODAIRPRS_FCV_X"      
#>  [67] "ODAIRPRS_FUV_X"       "ODAIRPRS_PRQ_X"       "ODAIRPRS_SV_X"       
#>  [70] "ODAIRPRS_TO_X"        "OFRSTOTH_FCV_X"       "OFRSTOTH_FUV_X"      
#>  [73] "OFRSTOTH_SV_X"        "OFRSTOTH_TO_X"        "OFRSTPRS_FCV"        
#>  [76] "OFRSTPRS_FUV"         "OFRSTPRS_SV"          "OFRSTPRS_TO"         
#>  [79] "OFRSTTIMBFEL_FCV_X"   "OFRSTTIMBFEL_FUV_X"   "OFRSTTIMBFEL_PRQ_X"  
#>  [82] "OFRSTTIMBFEL_SV_X"    "OFRSTTIMBFEL_TO_X"    "OFRSTTIMBSTD_SV_X"   
#>  [85] "OFRSTTIMBSTD_TO_X"    "OGOATDAIRPRS_CV"      "OGOATDAIRPRS_FCV"    
#>  [88] "OGOATDAIRPRS_FUV"     "OGOATDAIRPRS_OV"      "OGOATDAIRPRS_PRQ"    
#>  [91] "OGOATDAIRPRS_SV"      "OGOATDAIRPRS_TO"      "OINTLQD_SV_X"        
#>  [94] "ONRGPRD_SV"           "OOGAOTH_FCV"          "OOGAOTH_FUV"         
#>  [97] "OOGAOTH_SV"           "OOGAOTH_TO"           "OSHEPDAIRPRS_CV"     
#> [100] "OSHEPDAIRPRS_FCV"     "OSHEPDAIRPRS_FUV"     "OSHEPDAIRPRS_OV"     
#> [103] "OSHEPDAIRPRS_PRQ"     "OSHEPDAIRPRS_SV"      "OSHEPDAIRPRS_TO"     
#> [106] "OTRISM_SV"            "OTRISM_TO_X"          "QAMMO_CV_X"          
#> [109] "QENTSPLOWQ_CV"        "QEWEGOATPRMOWQ_CV"    "QEWEGOATPRMOWQ_OV"   
#> [112] "QEWEGOATPRMOWQ_PQ"    "QEWEGOATPRMOWQ_Q"     "QEWEGOATPRMTX_V"     
#> [115] "QMANORGOWQ_CV"        "QMANORGOWQ_OV"        "QMANORGOWQ_PQ"       
#> [118] "QMANORGOWQ_Q"         "QMANORGOWQ_SQ"        "QMANORGRTIN_P"       
#> [121] "QMANORGRTIN_Q"        "QMANORGRTOT_R"        "QMANORG_DY_X"        
#> [124] "QMLKOWQ_CV"           "QMLKOWQ_OV"           "QMLKOWQ_SQ"          
#> [127] "QMLKRTOT_Q"           "QMLKRTOT_R"           "QPOTST_CV_X"         
#> [130] "QSCOWPRMOWQ_CV"       "QSCOWPRMOWQ_OV"       "QSCOWPRMOWQ_SQ"      
#> [133] "QSCOWPRMRTOT_R"       "QSPSSPLOWQ_CV_X"      "QSUGBTOWQ_OV"        
#> [136] "QSUGBTOWQ_PQ"         "QSUGBTOWQ_Q"          "QSUGBTOWQ_SQ"        
#> [139] "QSUGBTRTOT_Q"         "QSUGBTRTOT_R"         "QTOBAC_CV_X"         
#> [142] "SA68ANIMOTHSUB_V"     "SA68BEFSECSUB_1_V"    "SA68BEFSECSUB_V"     
#> [145] "SA68COSTSUB_V"        "SA68CRPOTHSUB_V"      "SA68DAIRSECSUB_V"    
#> [148] "SA68OTHXCOSTSUB_V"    "SA68RICESECSUB_V"     "SA68SHEPGTSECSUB_1_V"
#> [151] "SA68SHEPGTSECSUB_V"   "SADVICE_X"            "SAEAWSUB_2_V"        
#> [154] "SAEAWSUB_3_V"         "SAEAWSUB_V"           "SCATTLE_X"           
#> [157] "SCOUARABLE_X"         "SCOUSHEEPGOAT_X"      "SCOWDAIRYCULL_X"     
#> [160] "SCRPCATCH_N"          "SDAIRSUB_V"           "SEFASUBGR_N"         
#> [163] "SEFASUBGR_T"          "SN2000SUB_2_V"        "SN2000SUB_V"         
#> [166] "SNFC_N"               "SNHNDMNTSUB_2_V"      "SNHNDMNTSUB_V"       
#> [169] "SOGACOSTSUB_V"        "SOTHANIMDUST_X"       "SPERMGRSN2000_T"     
#> [172] "SPERMGRSNON2000_T"    "SSAPS_1_V"            "SSAPS_V"             
#> [175] "SSAREAPAY_X"          "SSCOWPRMADD_V"        "SSPAY_X"             
#> [178] "SSPSN_1_V"            "SSPSN_N_X"            "SSPSN_V"             
#> [181] "SSPSSETASD_N_X"       "SSPSSETASD_V_X"       "SSPSTOT_N_X"         
#> [184] "SSPSTOT_V_X"          "SWHEATD_X"            "UAASHARED"           
#> [187] "VSAL_X"               "WPCCA_W1"             "WPCCA_Y1"            
#> [190] "WPRM_W1_TOT"          "WPRM_Y1_TOT"          "WUCCA_W1"            
#> [193] "WUCCA_Y1"             "WUCCA_Y2"             "WURHNM_W1_TOT"       
#> [196] "WURHNM_Y1_TOT"        "WURHOAM_P_1"          "WURHOAM_P_2"         
#> [199] "WURHOAM_P_3"          "WURHOAM_P_4"          "WURHOAM_P_5"         
#> [202] "WURHOAM_W1_1"         "WURHOAM_W1_2"         "WURHOAM_W1_3"        
#> [205] "WURHOAM_W1_4"         "WURHOAM_W1_5"         "WURHOAM_Y1_1"        
#> [208] "WURHOAM_Y1_2"         "WURHOAM_Y1_3"         "WURHOAM_Y1_4"        
#> [211] "WURHOAM_Y1_5"         "WURMNH_W1_TOT"        "WURMNH_Y1_TOT"       
#> 
#> 
#> $discarded_farms
#> NULL
#> 
#> $other_land_use
#> # A tibble: 0 × 31
#> # ℹ 31 variables: ID <chr>, YEAR <chr>, COUNTRY <chr>, FADN_code_letter <chr>,
#> #   FCV <dbl>, FUV <dbl>, PRQ <dbl>, SQ <dbl>, SV <dbl>, TA <dbl>, TO <dbl>,
#> #   CV <dbl>, ENTA <dbl>, OV <dbl>, IRTA <dbl>, area_ha <dbl>, prod_t <dbl>,
#> #   sales_t <dbl>, land_use_type <chr>, species <chr>, yield <dbl>,
#> #   NUTS1 <chr>, NUTS2 <chr>, NUTS3 <chr>, default_forage_yield <lgl>,
#> #   yield_ratio <dbl>, default_forage_prod <lgl>, default_crop_yield <lgl>,
#> #   default_crop_prod <lgl>, default_sales_to_prod <lgl>, …
#> 
#> $removed_crops
#> # A tibble: 2 × 31
#>   ID    YEAR  COUNTRY FADN_code_letter   FCV   FUV   PRQ    SQ    SV    TA    TO
#>   <chr> <chr> <chr>   <chr>            <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>
#> 1 FARM… 2017  BEL     CMZ                  0     0     0     0     0     0 8227.
#> 2 FARM… 2017  BEL     COAT                 0     0     0     0     0     0  977.
#> # ℹ 20 more variables: CV <dbl>, ENTA <dbl>, OV <dbl>, IRTA <dbl>,
#> #   area_ha <dbl>, prod_t <dbl>, sales_t <dbl>, land_use_type <chr>,
#> #   species <chr>, yield <dbl>, NUTS1 <chr>, NUTS2 <chr>, NUTS3 <chr>,
#> #   default_forage_yield <lgl>, yield_ratio <dbl>, default_forage_prod <lgl>,
#> #   default_crop_yield <lgl>, default_crop_prod <lgl>,
#> #   default_sales_to_prod <lgl>, default_avrg_yield_crop <lgl>
#> 
#> 
```
