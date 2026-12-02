# Package index

## Data

- [`data_extra`](https://sarah-huet.github.io/FADN2Footprint/reference/data_extra.md)
  : Extra reference tables and parameters used by FADN2Footprint

- [`dict_FADN`](https://sarah-huet.github.io/FADN2Footprint/reference/dict_FADN.md)
  :

  FADN2Footprint variable dictionary (`dict_FADN`)

- [`EF_electricity`](https://sarah-huet.github.io/FADN2Footprint/reference/EF_electricity.md)
  : GHG emission factors for electricity consumption

- [`EUROSTAT_elec_price`](https://sarah-huet.github.io/FADN2Footprint/reference/EUROSTAT_elec_price.md)
  : EUROSTAT electricity prices (€/kWh, annual mean from semester data)

- [`EUROSTAT_gaz_price`](https://sarah-huet.github.io/FADN2Footprint/reference/EUROSTAT_gaz_price.md)
  : EUROSTAT natural gas prices (€/GJ, annual mean from semester data)

- [`EUROSTAT_input_price`](https://sarah-huet.github.io/FADN2Footprint/reference/EUROSTAT_input_price.md)
  : EUROSTAT input prices for feed and other agricultural inputs
  (€/tonne)

- [`ref_fuel_wob`](https://sarah-huet.github.io/FADN2Footprint/reference/ref_fuel_wob.md)
  : Weekly Oil Bulletin fuel prices (without taxes), by country and year

- [`UNFCCC_data`](https://sarah-huet.github.io/FADN2Footprint/reference/UNFCCC_data.md)
  : UNFCCC CRT 2026 Reference Data for Agriculture and Energy

## Data Preparation

Loading, validating and harmonising input data

- [`farm_data()`](https://sarah-huet.github.io/FADN2Footprint/reference/accessors.md)
  [`crop_data()`](https://sarah-huet.github.io/FADN2Footprint/reference/accessors.md)
  [`herd_data()`](https://sarah-huet.github.io/FADN2Footprint/reference/accessors.md)
  [`input_data()`](https://sarah-huet.github.io/FADN2Footprint/reference/accessors.md)
  [`output_data()`](https://sarah-huet.github.io/FADN2Footprint/reference/accessors.md)
  : Accessors for FADN2Footprint Objects

- [`data_4FADN2Footprint()`](https://sarah-huet.github.io/FADN2Footprint/reference/data_4FADN2Footprint.md)
  :

  Constructor: Build a `FADN2Footprint` object from raw FADN data

- [`f_output_econ_alloc()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_output_econ_alloc.md)
  : Economic allocation of farm outputs

## Practice Inference — Crops

Infer crop management practices from FADN

- [`f_crop_diversity()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_crop_diversity.md)
  :

  Function to estimate crop diversity based on FADN data
  `crop_diversity` Create a tibble with the following variables:
  'farm_id', 'land_use_type', 'Shannon', 'crop_nb_LU'

- [`f_ground_cover()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_ground_cover.md)
  :

  Function to estimate ground cover based on FADN, LPIS and SENTINEL-2
  data `ground_cover` Create a tibble with the following variables:
  'farm_id', 'land_use_type', 'ground_cover'

- [`f_hedge_density()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_hedge_density.md)
  :

  Function to estimate hedge density based on FADN and LPIS data
  `f_hedge_density` Create a tibble with the following variables:
  'farm_id', 'land_use_type', 'hedge_density'

- [`f_mean_field_size()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_mean_field_size.md)
  :

  Function to estimate hedge density based on FADN and LPIS data
  `mean_field_size` Create a tibble with the following variables:
  'farm_id', 'land_use_type', 'mean_field_size'

- [`f_n_ferti()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_n_ferti.md)
  : Calculate Nitrogen Fertilization for Crops and Grasslands

- [`f_plant_prot()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_plant_prot.md)
  :

  Function to estimate Plant Protection Agents based on FADN data
  `plant_prot` Create a tibble with the following variables: 'farm_id',
  'crop', 'TFI_ha'

- [`f_share_Nmin_ferti()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_share_Nmin_ferti.md)
  :

  Function to estimate the share of fertilizer based on either FADN or
  RICA data `share_Nmin_ferti` Create a tibble with 4 variables:
  'farm_id', 'land_use_type', 'crop', 'A.4.3'

- [`f_tillage()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_tillage.md)
  : Estimate tillage intensity from diesel consumption

- [`infer_practices()`](https://sarah-huet.github.io/FADN2Footprint/reference/infer_practices.md)
  :

  Function to estimate agricultural practices based on FADN data
  `infer_practices` Create a tibble with 4 variables: 'farm_id',
  'land_use_type', 'crop', 'A.4.3'

## Practice Inference — Livestock

Infer herding practices from FADN

- [`f_feed_offfarm()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_feed_offfarm.md)
  : Estimate off‑farm (purchased) livestock feed quantities and
  qualities

- [`f_feed_onfarm()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_feed_onfarm.md)
  : Estimate on‑farm produced livestock feed quantities and qualities

- [`f_herd_activities()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_herd_activities.md)
  : Determine herd participation in farm activities (milk, meat, eggs,
  etc.)

- [`f_herd_feed()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_herd_feed.md)
  : Estimate livestock feed quantity and quality from on-farm and
  purchased sources

- [`f_herd_rearing_param_cattle()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_herd_rearing_param_cattle.md)
  :

  Function to estimate off-farm animals of the cattle herd based on FADN
  data `f_herd_rearing_param_cattle` Estimate off-farm animals of the
  cattle herd

- [`f_herd_rearing_param_poultry()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_herd_rearing_param_poultry.md)
  :

  Function to estimate off-farm animals of the poultry herd based on
  FADN data `f_herd_rearing_param_poultry` Estimate off-farm animals of
  the poultry herd

- [`f_herd_rearing_param_sheep()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_herd_rearing_param_sheep.md)
  :

  Function to estimate rearing parameters of the sheep herd based on
  FADN data `f_herd_rearing_param_sheep` Estimate rearing parameters of
  the sheep herd

- [`f_herd_rearing_param_swine()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_herd_rearing_param_swine.md)
  :

  Function to estimate off-farm animals of the swine herd based on FADN
  data `f_herd_rearing_param_swine` Estimate off-farm animals of the
  swine herd

- [`f_herding_practices()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_herding_practices.md)
  : Compute herding practices indicators for dairy cattle from a
  FADN2Footprint object

- [`f_livestock_density()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_livestock_density.md)
  :

  Function to estimate the farm livestock density based on FADN data
  `livestock_density` Create a tibble with the following variables:
  'farm_id', 'crop', 'TFI_ha'

- [`f_n_excr()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_n_excr.md)
  : Estimate livestock nitrogen excretion by species and herd category

- [`infer_practices()`](https://sarah-huet.github.io/FADN2Footprint/reference/infer_practices.md)
  :

  Function to estimate agricultural practices based on FADN data
  `infer_practices` Create a tibble with 4 variables: 'farm_id',
  'land_use_type', 'crop', 'A.4.3'

## Practice Inference — Pseudoherd

Estimate pseudoherd from FADN

- [`f_GHGE_pseudoherd_output_cattle()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_pseudoherd_output_cattle.md)
  : Calculate GHG emission intensity of cattle pseudoherd outputs (milk
  and meat)

- [`f_GHGE_pseudoherd_output_poultry()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_pseudoherd_output_poultry.md)
  : Calculate GHG emission intensity of poultry pseudoherd outputs (eggs
  and meat)

- [`f_GHGE_pseudoherd_output_swine()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_pseudoherd_output_swine.md)
  : Calculate GHG emission intensity of swine pseudoherd outputs (meat)

- [`f_pseudoherd_animals()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_pseudoherd_animals.md)
  : Estimate pseudoherd animals

- [`f_pseudoherd_cattle()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_pseudoherd_cattle.md)
  : Estimate off-farm animals of the cattle pseudoherd

- [`f_pseudoherd_output_off_farm()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_pseudoherd_output_off_farm.md)
  : Estimate off-farm pseudoherd output (meat and living animals)

- [`f_pseudoherd_poultry()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_pseudoherd_poultry.md)
  : Estimate pseudo-herd for poultry based on egg and meat workshops

- [`f_pseudoherd_sheep()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_pseudoherd_sheep.md)
  :

  Function to estimate off-farm animals of the sheep herd based on FADN
  data `f_pseudoherd_sheep` Estimate off-farm animals of the sheep herd

- [`f_pseudoherd_swine()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_pseudoherd_swine.md)
  : Estimate pseudo-herd for swine based on rearing stage balancing

## Practice Inference — Landscape

Landscape indicators from LPIS and maps

## Environmental Footprint - GHGE

Compute GHG emissions from FADN, biodiversity, water

- [`compute_footprint_ghg()`](https://sarah-huet.github.io/FADN2Footprint/reference/compute_footprint_ghg.md)
  : Compute greenhouse gas emissions (GHGE) footprints for crops and
  herd outputs
- [`f_GHGE_ch4_enteric()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_ch4_enteric.md)
  : Calculate CH4 Emissions from Enteric Fermentation
- [`f_GHGE_ch4_manure()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_ch4_manure.md)
  : Calculate CH4 Emissions from Manure Management
- [`f_GHGE_crops()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_crops.md)
  : Estimate Greenhouse Gas Emissions for Crop Activities
- [`f_GHGE_elec()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_elec.md)
  : Estimate GHG Emissions from On-Farm Electricity Consumption
- [`f_GHGE_farm()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_farm.md)
  : Compute farm-scale greenhouse gas emissions (GHGE)
- [`f_GHGE_feed()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_feed.md)
  : Estimate GHG Emissions from Livestock Feed (On-Farm and Off-Farm)
- [`f_GHGE_ferti_prod()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_ferti_prod.md)
  : Calculate GHG Emissions from Mineral Fertiliser Production
- [`f_GHGE_fuels()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_fuels.md)
  : Calculate GHG Emissions from On-Farm Fuel Combustion
- [`f_GHGE_herd()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_herd.md)
  : Compute greenhouse gas emissions from livestock and their feed
- [`f_GHGE_herd_output()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_herd_output.md)
  : Compute GHG emission intensity of livestock outputs (milk, meat,
  eggs)
- [`f_GHGE_n2o_manure()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_n2o_manure.md)
  : Calculate N2O Emissions from Manure Management
- [`f_GHGE_n2o_msoils()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_n2o_msoils.md)
  : Calculate N2O Emissions from Managed Soils
- [`f_GHGE_pseudoherd()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_pseudoherd.md)
  : Compute greenhouse gas emissions from pseudoherd livestock and their
  feed
- [`f_GHGE_pseudoherd_output()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_pseudoherd_output.md)
  : Estimate Greenhouse Gas Emissions for Pseudoherd Outputs
- [`f_GHGE_pseudoherd_output_cattle()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_pseudoherd_output_cattle.md)
  : Calculate GHG emission intensity of cattle pseudoherd outputs (milk
  and meat)
- [`f_GHGE_pseudoherd_output_poultry()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_pseudoherd_output_poultry.md)
  : Calculate GHG emission intensity of poultry pseudoherd outputs (eggs
  and meat)
- [`f_GHGE_pseudoherd_output_swine()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_pseudoherd_output_swine.md)
  : Calculate GHG emission intensity of swine pseudoherd outputs (meat)

## Environmental Footprint - Biodiversity

Compute biodiversity impact from FADN

- [`compute_footprint_biodiv()`](https://sarah-huet.github.io/FADN2Footprint/reference/compute_footprint_biodiv.md)
  : Compute biodiversity (BVIAS) footprints for crops, herd feed and
  outputs

- [`data_for_BVIAS()`](https://sarah-huet.github.io/FADN2Footprint/reference/data_for_BVIAS.md)
  :

  Intermediate functions n°1 for the estimation of BVI for crops
  `data_for_BVIAS` Create a tibble with the following variables:
  "farm_id", "crop", "land_use_type", "metric_code", "value", "max",
  "x_norm", "org_farming"

- [`f_BVIAS_crops()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_BVIAS_crops.md)
  : Estimate Biodiversity Value Index (BVI) for Crops

- [`f_BVIAS_feed()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_BVIAS_feed.md)
  : Estimate biodiversity value-impact scores (BVI) per hectare and per
  tonne for herd feed

- [`f_BVIAS_herd_output()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_BVIAS_herd_output.md)
  : Estimate biodiversity value-impact scores (BVI) for herd outputs
  (milk, meat, eggs)

## Helpers

- [`h_average_practices()`](https://sarah-huet.github.io/FADN2Footprint/reference/h_average_practices.md)
  : Helpers for FADN2Footprint package: Impute Average Practices using
  Hierarchical Fallback
- [`h_create_dictionary_template()`](https://sarah-huet.github.io/FADN2Footprint/reference/h_create_dictionary_template.md)
  : Create a template Excel file for national-to-EU FADN dictionary
- [`h_pivot_national_fadn()`](https://sarah-huet.github.io/FADN2Footprint/reference/h_pivot_national_fadn.md)
  : Pivot and convert a national FADN to EU FADN format
- [`h_read_dictionary()`](https://sarah-huet.github.io/FADN2Footprint/reference/h_read_dictionary.md)
  : Read a filled conversion dictionary from Excel
- [`h_stack_country_tables()`](https://sarah-huet.github.io/FADN2Footprint/reference/h_stack_country_tables.md)
  : Stack multiple countries of EU FADN data into combined tables
- [`h_stack_yearly_tables()`](https://sarah-huet.github.io/FADN2Footprint/reference/h_stack_yearly_tables.md)
  : Stack multiple years of national FADN raw data into combined tables
- [`h_validate_dictionary()`](https://sarah-huet.github.io/FADN2Footprint/reference/h_validate_dictionary.md)
  : Validate a conversion dictionary
- [`m_keep_farms()`](https://sarah-huet.github.io/FADN2Footprint/reference/m_keep_farms.md)
  : Keep (retain) only specific farms in a FADN2Footprint object
- [`m_prune_farms()`](https://sarah-huet.github.io/FADN2Footprint/reference/m_prune_farms.md)
  : Prune farms from a FADN2Footprint object based on filtering
  conditions
- [`m_remove_farms()`](https://sarah-huet.github.io/FADN2Footprint/reference/m_remove_farms.md)
  : Remove farms from a FADN2Footprint object

## Other

- [`EF_electricity`](https://sarah-huet.github.io/FADN2Footprint/reference/EF_electricity.md)
  : GHG emission factors for electricity consumption

- [`EUROSTAT_elec_price`](https://sarah-huet.github.io/FADN2Footprint/reference/EUROSTAT_elec_price.md)
  : EUROSTAT electricity prices (€/kWh, annual mean from semester data)

- [`EUROSTAT_gaz_price`](https://sarah-huet.github.io/FADN2Footprint/reference/EUROSTAT_gaz_price.md)
  : EUROSTAT natural gas prices (€/GJ, annual mean from semester data)

- [`EUROSTAT_input_price`](https://sarah-huet.github.io/FADN2Footprint/reference/EUROSTAT_input_price.md)
  : EUROSTAT input prices for feed and other agricultural inputs
  (€/tonne)

- [`FADN2Footprint-class`](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-class.md)
  : FADN2Footprint S4 class

- [`UNFCCC_data`](https://sarah-huet.github.io/FADN2Footprint/reference/UNFCCC_data.md)
  : UNFCCC CRT 2026 Reference Data for Agriculture and Energy

- [`farm_data()`](https://sarah-huet.github.io/FADN2Footprint/reference/accessors.md)
  [`crop_data()`](https://sarah-huet.github.io/FADN2Footprint/reference/accessors.md)
  [`herd_data()`](https://sarah-huet.github.io/FADN2Footprint/reference/accessors.md)
  [`input_data()`](https://sarah-huet.github.io/FADN2Footprint/reference/accessors.md)
  [`output_data()`](https://sarah-huet.github.io/FADN2Footprint/reference/accessors.md)
  : Accessors for FADN2Footprint Objects

- [`compute_footprint_biodiv()`](https://sarah-huet.github.io/FADN2Footprint/reference/compute_footprint_biodiv.md)
  : Compute biodiversity (BVIAS) footprints for crops, herd feed and
  outputs

- [`compute_footprint_ghg()`](https://sarah-huet.github.io/FADN2Footprint/reference/compute_footprint_ghg.md)
  : Compute greenhouse gas emissions (GHGE) footprints for crops and
  herd outputs

- [`data_4FADN2Footprint()`](https://sarah-huet.github.io/FADN2Footprint/reference/data_4FADN2Footprint.md)
  :

  Constructor: Build a `FADN2Footprint` object from raw FADN data

- [`data_extra`](https://sarah-huet.github.io/FADN2Footprint/reference/data_extra.md)
  : Extra reference tables and parameters used by FADN2Footprint

- [`data_for_BVIAS()`](https://sarah-huet.github.io/FADN2Footprint/reference/data_for_BVIAS.md)
  :

  Intermediate functions n°1 for the estimation of BVI for crops
  `data_for_BVIAS` Create a tibble with the following variables:
  "farm_id", "crop", "land_use_type", "metric_code", "value", "max",
  "x_norm", "org_farming"

- [`dict_FADN`](https://sarah-huet.github.io/FADN2Footprint/reference/dict_FADN.md)
  :

  FADN2Footprint variable dictionary (`dict_FADN`)

- [`f_BVIAS_crops()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_BVIAS_crops.md)
  : Estimate Biodiversity Value Index (BVI) for Crops

- [`f_BVIAS_feed()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_BVIAS_feed.md)
  : Estimate biodiversity value-impact scores (BVI) per hectare and per
  tonne for herd feed

- [`f_BVIAS_herd_output()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_BVIAS_herd_output.md)
  : Estimate biodiversity value-impact scores (BVI) for herd outputs
  (milk, meat, eggs)

- [`f_GHGE_ch4_enteric()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_ch4_enteric.md)
  : Calculate CH4 Emissions from Enteric Fermentation

- [`f_GHGE_ch4_manure()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_ch4_manure.md)
  : Calculate CH4 Emissions from Manure Management

- [`f_GHGE_crops()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_crops.md)
  : Estimate Greenhouse Gas Emissions for Crop Activities

- [`f_GHGE_elec()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_elec.md)
  : Estimate GHG Emissions from On-Farm Electricity Consumption

- [`f_GHGE_farm()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_farm.md)
  : Compute farm-scale greenhouse gas emissions (GHGE)

- [`f_GHGE_feed()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_feed.md)
  : Estimate GHG Emissions from Livestock Feed (On-Farm and Off-Farm)

- [`f_GHGE_ferti_prod()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_ferti_prod.md)
  : Calculate GHG Emissions from Mineral Fertiliser Production

- [`f_GHGE_fuels()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_fuels.md)
  : Calculate GHG Emissions from On-Farm Fuel Combustion

- [`f_GHGE_herd()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_herd.md)
  : Compute greenhouse gas emissions from livestock and their feed

- [`f_GHGE_herd_output()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_herd_output.md)
  : Compute GHG emission intensity of livestock outputs (milk, meat,
  eggs)

- [`f_GHGE_herd_output_cattle()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_herd_output_cattle.md)
  : Calculate GHG emission intensity of cattle outputs (milk and meat)

- [`f_GHGE_herd_output_poultry()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_herd_output_poultry.md)
  : Calculate GHG emission intensity of poultry outputs (eggs and meat)

- [`f_GHGE_herd_output_swine()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_herd_output_swine.md)
  : Calculate GHG emission intensity of swine outputs (meat)

- [`f_GHGE_n2o_manure()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_n2o_manure.md)
  : Calculate N2O Emissions from Manure Management

- [`f_GHGE_n2o_msoils()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_n2o_msoils.md)
  : Calculate N2O Emissions from Managed Soils

- [`f_GHGE_pseudoherd()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_pseudoherd.md)
  : Compute greenhouse gas emissions from pseudoherd livestock and their
  feed

- [`f_GHGE_pseudoherd_output()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_pseudoherd_output.md)
  : Estimate Greenhouse Gas Emissions for Pseudoherd Outputs

- [`f_GHGE_pseudoherd_output_cattle()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_pseudoherd_output_cattle.md)
  : Calculate GHG emission intensity of cattle pseudoherd outputs (milk
  and meat)

- [`f_GHGE_pseudoherd_output_poultry()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_pseudoherd_output_poultry.md)
  : Calculate GHG emission intensity of poultry pseudoherd outputs (eggs
  and meat)

- [`f_GHGE_pseudoherd_output_swine()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_pseudoherd_output_swine.md)
  : Calculate GHG emission intensity of swine pseudoherd outputs (meat)

- [`f_crop_diversity()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_crop_diversity.md)
  :

  Function to estimate crop diversity based on FADN data
  `crop_diversity` Create a tibble with the following variables:
  'farm_id', 'land_use_type', 'Shannon', 'crop_nb_LU'

- [`f_feed_offfarm()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_feed_offfarm.md)
  : Estimate off‑farm (purchased) livestock feed quantities and
  qualities

- [`f_feed_onfarm()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_feed_onfarm.md)
  : Estimate on‑farm produced livestock feed quantities and qualities

- [`f_ground_cover()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_ground_cover.md)
  :

  Function to estimate ground cover based on FADN, LPIS and SENTINEL-2
  data `ground_cover` Create a tibble with the following variables:
  'farm_id', 'land_use_type', 'ground_cover'

- [`f_hedge_density()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_hedge_density.md)
  :

  Function to estimate hedge density based on FADN and LPIS data
  `f_hedge_density` Create a tibble with the following variables:
  'farm_id', 'land_use_type', 'hedge_density'

- [`f_herd_activities()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_herd_activities.md)
  : Determine herd participation in farm activities (milk, meat, eggs,
  etc.)

- [`f_herd_feed()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_herd_feed.md)
  : Estimate livestock feed quantity and quality from on-farm and
  purchased sources

- [`f_herd_rearing_param_cattle()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_herd_rearing_param_cattle.md)
  :

  Function to estimate off-farm animals of the cattle herd based on FADN
  data `f_herd_rearing_param_cattle` Estimate off-farm animals of the
  cattle herd

- [`f_herd_rearing_param_poultry()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_herd_rearing_param_poultry.md)
  :

  Function to estimate off-farm animals of the poultry herd based on
  FADN data `f_herd_rearing_param_poultry` Estimate off-farm animals of
  the poultry herd

- [`f_herd_rearing_param_sheep()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_herd_rearing_param_sheep.md)
  :

  Function to estimate rearing parameters of the sheep herd based on
  FADN data `f_herd_rearing_param_sheep` Estimate rearing parameters of
  the sheep herd

- [`f_herd_rearing_param_swine()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_herd_rearing_param_swine.md)
  :

  Function to estimate off-farm animals of the swine herd based on FADN
  data `f_herd_rearing_param_swine` Estimate off-farm animals of the
  swine herd

- [`f_herding_practices()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_herding_practices.md)
  : Compute herding practices indicators for dairy cattle from a
  FADN2Footprint object

- [`f_livestock_density()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_livestock_density.md)
  :

  Function to estimate the farm livestock density based on FADN data
  `livestock_density` Create a tibble with the following variables:
  'farm_id', 'crop', 'TFI_ha'

- [`f_mean_field_size()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_mean_field_size.md)
  :

  Function to estimate hedge density based on FADN and LPIS data
  `mean_field_size` Create a tibble with the following variables:
  'farm_id', 'land_use_type', 'mean_field_size'

- [`f_n_excr()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_n_excr.md)
  : Estimate livestock nitrogen excretion by species and herd category

- [`f_n_ferti()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_n_ferti.md)
  : Calculate Nitrogen Fertilization for Crops and Grasslands

- [`f_output_econ_alloc()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_output_econ_alloc.md)
  : Economic allocation of farm outputs

- [`f_plant_prot()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_plant_prot.md)
  :

  Function to estimate Plant Protection Agents based on FADN data
  `plant_prot` Create a tibble with the following variables: 'farm_id',
  'crop', 'TFI_ha'

- [`f_pseudoherd_animals()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_pseudoherd_animals.md)
  : Estimate pseudoherd animals

- [`f_pseudoherd_cattle()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_pseudoherd_cattle.md)
  : Estimate off-farm animals of the cattle pseudoherd

- [`f_pseudoherd_output_off_farm()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_pseudoherd_output_off_farm.md)
  : Estimate off-farm pseudoherd output (meat and living animals)

- [`f_pseudoherd_poultry()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_pseudoherd_poultry.md)
  : Estimate pseudo-herd for poultry based on egg and meat workshops

- [`f_pseudoherd_sheep()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_pseudoherd_sheep.md)
  :

  Function to estimate off-farm animals of the sheep herd based on FADN
  data `f_pseudoherd_sheep` Estimate off-farm animals of the sheep herd

- [`f_pseudoherd_swine()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_pseudoherd_swine.md)
  : Estimate pseudo-herd for swine based on rearing stage balancing

- [`f_share_Nmin_ferti()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_share_Nmin_ferti.md)
  :

  Function to estimate the share of fertilizer based on either FADN or
  RICA data `share_Nmin_ferti` Create a tibble with 4 variables:
  'farm_id', 'land_use_type', 'crop', 'A.4.3'

- [`f_tillage()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_tillage.md)
  : Estimate tillage intensity from diesel consumption

- [`h_average_practices()`](https://sarah-huet.github.io/FADN2Footprint/reference/h_average_practices.md)
  : Helpers for FADN2Footprint package: Impute Average Practices using
  Hierarchical Fallback

- [`h_create_dictionary_template()`](https://sarah-huet.github.io/FADN2Footprint/reference/h_create_dictionary_template.md)
  : Create a template Excel file for national-to-EU FADN dictionary

- [`h_generate_mock_data()`](https://sarah-huet.github.io/FADN2Footprint/reference/h_generate_mock_data.md)
  : Generate mock FADN data from descriptive statistics

- [`h_pivot_national_fadn()`](https://sarah-huet.github.io/FADN2Footprint/reference/h_pivot_national_fadn.md)
  : Pivot and convert a national FADN to EU FADN format

- [`h_read_dictionary()`](https://sarah-huet.github.io/FADN2Footprint/reference/h_read_dictionary.md)
  : Read a filled conversion dictionary from Excel

- [`h_stack_country_tables()`](https://sarah-huet.github.io/FADN2Footprint/reference/h_stack_country_tables.md)
  : Stack multiple countries of EU FADN data into combined tables

- [`h_stack_yearly_tables()`](https://sarah-huet.github.io/FADN2Footprint/reference/h_stack_yearly_tables.md)
  : Stack multiple years of national FADN raw data into combined tables

- [`h_validate_dictionary()`](https://sarah-huet.github.io/FADN2Footprint/reference/h_validate_dictionary.md)
  : Validate a conversion dictionary

- [`infer_practices()`](https://sarah-huet.github.io/FADN2Footprint/reference/infer_practices.md)
  :

  Function to estimate agricultural practices based on FADN data
  `infer_practices` Create a tibble with 4 variables: 'farm_id',
  'land_use_type', 'crop', 'A.4.3'

- [`m_keep_farms()`](https://sarah-huet.github.io/FADN2Footprint/reference/m_keep_farms.md)
  : Keep (retain) only specific farms in a FADN2Footprint object

- [`m_prune_farms()`](https://sarah-huet.github.io/FADN2Footprint/reference/m_prune_farms.md)
  : Prune farms from a FADN2Footprint object based on filtering
  conditions

- [`m_remove_farms()`](https://sarah-huet.github.io/FADN2Footprint/reference/m_remove_farms.md)
  : Remove farms from a FADN2Footprint object

- [`ref_fuel_wob`](https://sarah-huet.github.io/FADN2Footprint/reference/ref_fuel_wob.md)
  : Weekly Oil Bulletin fuel prices (without taxes), by country and year

- [`validate_against_literature()`](https://sarah-huet.github.io/FADN2Footprint/reference/validate_against_literature.md)
  : Compare package estimates to literature reference values
