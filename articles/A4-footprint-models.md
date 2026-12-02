# Computing Environmental Footprint from FADN

## General LCA-spirit approach & system boundaries diagram

### Estimated impacts

The package estimates the following environmental impacts

- **Climate impact** (IPCC Guidelines): estimation of GHG emissions from
  agriculture (nitrogen use, enteric fermentation, manure management),
  energy and upstream industrial processes (production of fertilizers,
  fuel and electricity use), and changes in carbon stocks (LULUCF, **not
  yet available in the current package version**).
- **Biodiversity impact** (BVIAS model): evaluated from on-farm
  practices (nitrogen fertilisation, pesticide use, crop diversity,
  field size, hedge density, and organic/conventional label) applied to
  farm cropland and grassland areas.
- **Water consumption and pollution**: blue/green water footprint and
  nutrient surplus–driven water pollution pathway (**not yet available
  in the current package version**).

### Scope definition

The FADN2Footprint package estimates the environmental footprint of
European farms using a life cycle assessment (LCA) spirit approach. The
system boundary is defined at the **farm gate**: all inputs entering the
farm and all emissions occurring on-farm or directly upstream of the
farm (scope 1 to scope 3) are accounted for, while downstream
processing, transport, and consumption are excluded.

The package covers two main scopes of emissions and impacts:

- **Scope 1 and 2 – On-farm direct emissions** (named farm):
  environmental impacts occurring physically on the farm, including
  emissions from enteric fermentation (CH₄), manure management (CH₄ and
  N₂O), managed soils (N₂O), and on-farm energy combustion (CO₂ from
  electricity and diesel consumption), biodiversity impact of crop and
  pasture management.
- **Scope 3 without purchased animals – Upstream supply chain
  emissions** (named pseudofarm): GHG emissions from the production of
  mineral (synthetic) nitrogen fertilisers, using a supply-chain-wide
  life cycle emission factor (4.572 kg CO₂-eq kg⁻¹ N; Edwards et al.,
  2019), environmental impact of the production of the purchased feed.
- **Scope 3 with animals** (named pseudo-herd): the classical LCA
  approach would consist in accounting for the environmental impact of
  purchased animals. In the case of livestock farms, this would result
  in inconsistent perimeters between farms specialized in breeding,
  which sell “unfinished” animals to other farms, and farms specialized
  in rearing, which sell “finished” animals to slaughterhouses. We
  therefore extend the approach by estimating the impact of the
  pseudo-herd, that is the complete herd consistent with the largest
  animal category: if fattening bovines are fewer than the expected
  number based on the number of suckling cows, fattening bovines are
  added to the pseudo-herd, and vice versa. See the [pseudo-herd
  method](https://sarah-huet.github.io/FADN2Footprint/articles/B1-method-practice-inference.html#sec-method-practices-pseudoherd)
  for details.

![System boundary diagram](FADN2Footprint_system_bound.png)

System boundary diagram

### Impact Allocation Strategy

Most of our data is only available at the farm level and we are
interested in the impact at the individual product level. Following the
JRC ILCD handbook (JRC, 2010), we avoid economic allocation wherever
possible by virtual subdivision of processes. In particular, we divide
farms into a dairy workshop (with all animals required to sustain
observed milk production, including calves and heifers raised to renew
dairy cows) and a meat workshop (with all animals dedicated to meat,
including calves and suckling cows necessary to renew fattening beefs).

#### Fertilizers and pesticides

Fertilizers and pesticides are virtually distributed to each crop
through a national allocation key based on the crop practices survey.
See XX for details.

#### Off-road diesel

Off-road diesel use was allocated in two steps. First, diesel
consumption for ploughing was estimated at crop level using tillage
intensity in L/ha (see
[`f_tillage()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_tillage.md))
multiplied by crop area, with crops not subject to tillage assigned zero
tillage diesel. Second, the remaining farm-level diesel consumption,
after subtracting tillage diesel, was economically allocated across
crops and livestock outputs. Crop-level diesel emissions hence sum up
the tillage-related and residual components. Diesel consumption values
are then multiplied by a fixed emission factor retrieve from the UNFCCC
CRF tables (see `f_ghg_diesel()`).

#### Heating fuel

We consider that heating fuels are mostly used for heating greenhouses
and livestock buildings. Indeed, in our test dataset, more than 80% of
crop specialists do not consume any heating fuel.  
Thus, we economically allocated heating fuel emissions between
greenhouse and livestock outputs. Nonetheless, if a farm do not have any
greenhouse or livestock but do consume heating fuel, we economically
allocate heating fuels to crop outputs.

``` math
ghg_{heating fuel,o} = ghg_{heating fuel,farm} \times econ\_alloc_o
```

#### Electricity emissions

Electricity emissions are economically allocated to individual products:

``` math
econ\_alloc_p = \frac{TO_p}{\sum_o TO_p}
```

where $`TO_p`$ is the economic output of product $`p`$. The allocated
electricity emissions for each product were then:

``` math
ghg_{elec,p} = ghg_{elec,farm} \times econ\_alloc_p
```

#### Livestock products

For cattle, animals are virtually distributed to the dairy herd or the
meat herd, and **economic allocation** is applied to co-products within
each herd (e.g., milk and cull cow meat from dairy herd) \[van der Werf
et al., 2009, JRC - IES, 2010\].

For sheep, as there is no “wool herd” per se, the wool production is
allocated across milk and meat herd according to livestock units in each
herd. Then, the herd impact is economically allocated across co-products
within each herd (e.g., milk and wool from dairy herd).

The herd impact is the sum of:

- the impact of all feed consumed (on-farm grown and purchased),

- direct on-farm emissions from animals (e.g., manure management,
  enteric fermentation),

- energy consumption allocated to the products.

### Functional units

Impacts are expressed per unit of **farm area** (ha) and subsequently
allocated to **farm products** using multiple functional units:

- per hectare (e.g., kg CO₂-eq ha⁻¹, BVI_(ha))
- per tonne of product (e.g., kg CO₂-eq t⁻¹, BVI_(t))
- per kcal (e.g., kg CO₂-eq kcal⁻¹, BVI_(kcal))
- per kg of protein (e.g., kg CO₂-eq kg protein⁻¹, BVI~kg protein~)

## Climate impact

### Estimation of greenhouse gas emissions

Greenhouse gas emissions are estimated based on IPCC tiers 2 guidelines
\[IPCC Task Force on National Greenhouse Gas Inventories et al., 2019\]
for the following emission sources ([Method
article](https://sarah-huet.github.io/FADN2Footprint/articles/articles/method-footprint-models.html#sec-method-ghge)):

- CH4 from enteric fermentation

- CH4 from manure management

- N2O from manure management

- N2O from managed soils

- CO2 from energy use

- CO2 and N2O from fertilizer production

- CO2 from carbon stock changes (**not yet available in the current
  package version**).

([**tbl-ghg-source?**](#ref-tbl-ghg-source)) describes the emission
sources included in our estimator for crops and animals.

Our approach is consistent with previous work that adapted the IPCC
framework for FADN data \[Coderoni and Esposti, 2015, Dabkien˙e et al.,
2020\]. The package goes further on the following aspects: - The diet of
animals is estimated at farm level, replacing fixed emission factors per
animal with estimates of enteric fermentation and nitrogen excretion
which reflect the amounts actually ingested by animals; - Farms are made
comparable to one another by using a consistent Scope 3 perimeter down
to the first processing stage (see Scope definition above); - The
package can be used with the European FADN, which is less detailed than
the national FADNs; - If used with a national FADN paired with the
national LPIS, we estimate CO2 from carbon stock changes (**not yet
available in the current package version**).

Before 2014 or 2017 (depending on countries), fertilizer use and fuel
use are approximated from their value. For more details see [Method
article](https://sarah-huet.github.io/FADN2Footprint/articles/articles/method-footprint-models.html#sec-method-ghge)).

``` r


# Install the package
#install.packages('FADN2Footprint')

# Load your data (here we use the mock data and dictionary included in the package)
data('mock_data')
data('dict_FADN')

# Build the S4 object
my_object = FADN2Footprint::data_4FADN2Footprint(
  df = mock_data$fadn_fict,
  var_dict = dict_FADN,
  id_cols = c("ID","YEAR","COUNTRY")
)

# Infer the practices
my_object_w_practices <- FADN2Footprint::infer_practices(my_object)

# Compute GHGE
my_object_GHGE <- FADN2Footprint::compute_footprint_ghg(my_object_w_practices)
```

### Output variables

Table 1 maps each source-level GHG emission variable to the aggregate
output indicators computed by the package.

:::

Rows represent individual emission variables, organized into four
groups: **crop emissions** (N₂O and CO₂ from fertilizer production,
diesel, and electricity), **herd feed emissions from on-farm crops**,
**herd feed emissions from pseudofarm**, and **direct livestock
emissions** (enteric CH₄, manure CH₄, and manure N₂O). Columns represent
aggregate indicators grouped into crop totals, herd feed totals,
herd-level GHG aggregates, and farm-level totals disaggregated by
greenhouse gas (CO₂, N₂O, CH₄). A **✓** indicates that the source
variable is directly summed into the aggregate; **✓₋f** signals
inclusion of the pseudofarm share *net of* the on-farm portion,
preventing double-counting when both farm-grown and purchased feeds
contribute to the same herd total; **acc.** denotes variables already
consolidated within the crop module and therefore not re-added at the
farm level. Empty cells indicate no contribution to that aggregate.

:::

### Total Greenhouse Gas Emissions from Crop Production

Total greenhouse gas emissions associated with crop production were
estimated at the farm × crop level by aggregating multiple emission
sources, combining both direct field-level emissions and upstream or
shared farm-level emissions allocated to individual crops.

#### Emission Sources

The following emission components were summed to obtain the total
crop-level GHG footprint:

``` math
ghg_{crop} = N_2O_d + N_2O_{ATD} + N_2O_L + ghg_{ferti prod} + ghg_{heating fuel} + ghg_{diesel} + ghg_{elec}
```

where:

- $`N_2O_d`$ = direct N₂O emissions from managed soils (kg CO₂-eq),
  covering synthetic and organic fertiliser application, crop residues,
  and grazing livestock dung and urine deposition, following IPCC
  Equations 11.1 ([**IPCC2006?**](#ref-IPCC2006);
  [**IPCC2019?**](#ref-IPCC2019));
- $`N_2O_{ATD}`$ = indirect N₂O emissions from atmospheric deposition of
  volatilised nitrogen (kg CO₂-eq);
- $`N_2O_L`$ = indirect N₂O emissions from nitrogen leaching and run-off
  (kg CO₂-eq);
- $`ghg_{ferti prod}`$ = upstream N2O and CO2 emissions from the
  manufacturing of synthetic nitrogen fertilisers (kg CO₂-eq);
- $`ghg_{diesel}`$ = GHG emissions from off-road diesel combustion
  allocated to the crop (kg CO₂-eq);
- $`ghg_{heating fuel}`$ = GHG emissions from heating fuel combustion
  allocated to the crop (kg CO₂-eq);
- $`ghg_{elec}`$ = GHG emissions from on-farm electricity consumption
  allocated to the crop (kg CO₂-eq). XX Il faudrait séparer engrais
  minéraux vs organiques vs résidus. Ca permet de faire un test de
  sensibilité en allouant les émissions liées aux apports organiques aux
  animaux au lieu des végétaux. Par contre, pas forcément nécessaire de
  distinguer direct et indirect, mais si c’est déjà fait, c’est sans
  doute plus simple de garder comme ça.

#### Limitations

N₂O emissions from soil organic matter mineralisation following land use
change, as well as carbon stock changes related to farm landscape
features (hedge density, ground cover, grassland management), are not
yet included in the current implementation.

``` r



# ── 1. Extract wheat GHGE ──────────────────────────────────────────────────────

# select farms that ar in the "Crop" type of farming
tmp_farms <- my_object_GHGE@farm |>
  dplyr::filter(TF8 == 1) |>
  dplyr::select(dplyr::all_of(my_object_GHGE@traceability$id_cols))

tmp_raw_wheat <- my_object_GHGE@footprints$GHGE$GHGE_crops |>
  dplyr::semi_join(tmp_farms, by = my_object_GHGE@traceability$id_cols) |>
  dplyr::filter(FADN_code_letter == "CWHTC") |>
  dplyr::mutate(
    dplyr::across(
      dplyr::matches("kgCO2e"),
      list(q95 = ~ quantile(.x, 0.95, na.rm = T, names = F)),
      .names = "{.col}_{.fn}"
    )
  )

# ── 2. Flag aberrant farms (above 95th percentile for total GHGE) ─────────────
tmp_aberrant_wheat <- tmp_raw_wheat |>
  dplyr::filter(total_ghg_crop_kgCO2e_per_ha > total_ghg_crop_kgCO2e_per_ha_q95 |
                  total_ghg_crop_kgCO2e_per_t > total_ghg_crop_kgCO2e_per_t_q95)

wheat_total  <- tmp_raw_wheat |>
  dplyr::anti_join(tmp_aberrant_wheat, by = my_object_GHGE@traceability$id_cols)

# Summarize wheat results for comparison
wheat_total_summary <- wheat_total |>
  dplyr::summarise(
    mean_kgCO2e_per_ha = mean(total_ghg_crop_kgCO2e_per_ha, na.rm = TRUE),
    sd_kgCO2e_per_ha = sd(total_ghg_crop_kgCO2e_per_ha, na.rm = TRUE),
    mean_kgCO2e_per_t = mean(total_ghg_crop_kgCO2e_per_t, na.rm = TRUE),
    sd_kgCO2e_per_t = sd(total_ghg_crop_kgCO2e_per_t, na.rm = TRUE),
    n_obs = n(),
    .by = COUNTRY
  )

# ── 3. Total GHGE distribution ─────────────────────────────────────────────────
ggplot(wheat_total ) +
  aes(x = total_ghg_crop_kgCO2e_per_ha) +
  geom_histogram(bins = 30L, fill = "#112446") +
  facet_wrap(vars(COUNTRY)) +
  labs(
    title    = "Wheat - Distribution of total GHGE (kg CO2e/ha)",
    subtitle = "Farms above the 95th percentile not displayed",
    x        = "kg CO2e/ha",
    y        = "Number of observation (farm x year)"
  ) +
  theme_minimal(base_size = 12)

ggplot(wheat_total ) +
  aes(x = COUNTRY, y = total_ghg_crop_kgCO2e_per_ha) +
  geom_boxplot(fill = "#2c7bb6", alpha = 0.7) +
  coord_flip() +
  labs(
    title = "Wheat - GHGE by country (kg CO2e/ha)",
    x     = NULL,
    y     = "kg CO2e/ha"
  ) +
  theme_minimal(base_size = 12)


ggplot(wheat_total ) +
  aes(x = total_ghg_crop_kgCO2e_per_t) +
  geom_histogram(bins = 30L, fill = "#112446") +
  facet_wrap(vars(COUNTRY)) +
  labs(
    title    = "Wheat - Distribution of total GHGE (kg CO2e/t)",
    subtitle = "Farms above the 95th percentile excluded",
    x        = "kg CO2e/t",
    y        = "Number of observation (farm x year)"
  ) +
  theme_minimal(base_size = 12)

ggplot(wheat_total ) +
  aes(x = COUNTRY, y = total_ghg_crop_kgCO2e_per_t) +
  geom_boxplot(fill = "#2c7bb6", alpha = 0.7) +
  coord_flip() +
  labs(
    title = "Wheat - GHGE by country (kg CO2e/t)",
    x     = NULL,
    y     = "kg CO2e/t"
  ) +
  theme_minimal(base_size = 12)

# ── 4. GHGE by component ───────────────────────────────────────────────────────
wheat_compo  <- wheat_total  |>
  dplyr::select(dplyr::all_of(my_object_GHGE@traceability$id_cols),
                dplyr::matches("kgCO2e_per_ha$")) |>
  tidyr::pivot_longer(cols = dplyr::matches("kgCO2e_per_ha$"),
                      names_to  = "component",
                      values_to = "kgCO2e_per_ha") |>
  dplyr::filter(component != "total_ghg_crop_kgCO2e_per_ha") 

wheat_compo_summary <- wheat_compo|>
  dplyr::summarise(
    kgCO2e_per_ha_mean = mean(kgCO2e_per_ha, na.rm = TRUE),
    kgCO2e_per_ha_sd   = sd(kgCO2e_per_ha,   na.rm = TRUE),
    .by = c(component, COUNTRY)
  )

ggplot(wheat_compo_summary ) +
  aes(x = COUNTRY, fill = component) +
  # stacked bars
  geom_bar(
    aes(y = kgCO2e_per_ha_mean),
    stat     = "identity",
    width    = 0.7,
    colour   = "white"
  ) +
  coord_flip() +
  scale_fill_brewer(palette = "Set2") +
  labs(
    title = "Wheat - Mean GHGE by component and country (kg CO2e/ha)",
    x     = NULL,
    y     = "kg CO2e/ha",
    fill  = "Component"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")



wheat_compo  <- wheat_total  |>
  dplyr::select(dplyr::all_of(my_object_GHGE@traceability$id_cols),
                dplyr::matches("kgCO2e_per_t$")) |>
  tidyr::pivot_longer(cols = dplyr::matches("kgCO2e_per_t$"),
                      names_to  = "component",
                      values_to = "kgCO2e_per_t") |>
  dplyr::filter(component != "total_ghg_crop_kgCO2e_per_t") 

wheat_compo_summary <- wheat_compo|>
  dplyr::summarise(
    kgCO2e_per_t_mean = mean(kgCO2e_per_t, na.rm = TRUE),
    kgCO2e_per_t_sd   = sd(kgCO2e_per_t,   na.rm = TRUE),
    .by = c(component, COUNTRY)
  )

ggplot(wheat_compo_summary ) +
  aes(x = COUNTRY, fill = component) +
  # stacked bars
  geom_bar(
    aes(y = kgCO2e_per_t_mean),
    stat     = "identity",
    width    = 0.7,
    colour   = "white"
  ) +
  coord_flip() +
  scale_fill_brewer(palette = "Set2") +
  labs(
    title = "Wheat - Mean GHGE by component and country (kg CO2e/t)",
    x     = NULL,
    y     = "kg CO2e/t",
    fill  = "Component"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")



# ── 5. Summary table ───────────────────────────────────────────────────────────
#XX this table contains many NaNs and NAs
wheat_compo_summary  |>
  dplyr::mutate(
    `Mean +/- SD (kg CO2e/t)` = sprintf("%.1f +/- %.1f", kgCO2e_per_t_mean, kgCO2e_per_t_sd)
  ) |>
  dplyr::select(COUNTRY, component, `Mean +/- SD (kg CO2e/t)`) |>
  tidyr::pivot_wider(names_from = COUNTRY, values_from = `Mean +/- SD (kg CO2e/t)`) |>
  kable(caption = "Wheat GHGE by component and country (FADN2Footprint estimate)") |>
  kable_styling(bootstrap_options = c("striped", "hover", "condensed"), full_width = FALSE)
```

``` r


# ── 1. Extract wheat GHGE ──────────────────────────────────────────────────────

# select farms that ar in the "Crop" type of farming
tmp_farms <- my_object_GHGE@farm |>
  dplyr::filter(TF8 == 1) |>
  dplyr::select(dplyr::all_of(my_object_GHGE@traceability$id_cols))

tmp_raw_wheat <- my_object_GHGE@footprints$GHGE$GHGE_crops |>
  dplyr::semi_join(tmp_farms, by = my_object_GHGE@traceability$id_cols) |>
  dplyr::filter(FADN_code_letter == "CWHTC") |>
  dplyr::mutate(
    dplyr::across(
      dplyr::matches("kgCO2e"),
      list(q95 = ~ quantile(.x, 0.95, na.rm = T, names = F)),
      .names = "{.col}_{.fn}"
    )
  )

# ── 2. Flag aberrant farms (above 95th percentile for total GHGE) ─────────────
tmp_aberrant_wheat <- tmp_raw_wheat |>
  dplyr::filter(total_ghg_crop_kgCO2e_per_ha > total_ghg_crop_kgCO2e_per_ha_q95 |
                  total_ghg_crop_kgCO2e_per_t > total_ghg_crop_kgCO2e_per_t_q95)

wheat_total  <- tmp_raw_wheat |>
  dplyr::anti_join(tmp_aberrant_wheat, by = my_object_GHGE@traceability$id_cols)

# Summarize wheat results for comparison
wheat_total_summary <- wheat_total |>
  dplyr::summarise(
    mean_kgCO2e_per_ha = mean(total_ghg_crop_kgCO2e_per_ha, na.rm = TRUE),
    sd_kgCO2e_per_ha = sd(total_ghg_crop_kgCO2e_per_ha, na.rm = TRUE),
    mean_kgCO2e_per_t = mean(total_ghg_crop_kgCO2e_per_t, na.rm = TRUE),
    sd_kgCO2e_per_t = sd(total_ghg_crop_kgCO2e_per_t, na.rm = TRUE),
    n_obs = n(),
    .by = COUNTRY
  )

# ── 3. Total GHGE distribution ─────────────────────────────────────────────────
ggplot(wheat_total ) +
  aes(x = total_ghg_crop_kgCO2e_per_t) +
  geom_histogram(bins = 30L, fill = "#112446") +
  facet_wrap(vars(COUNTRY)) +
  labs(
    title    = "Wheat - Distribution of total GHGE (kg CO2e/t)",
    subtitle = "Farms above the 95th percentile excluded",
    x        = "kg CO2e/t",
    y        = "Number of observation (farm x year)"
  ) +
  theme_minimal(base_size = 12)

ggplot(wheat_total ) +
  aes(x = COUNTRY, y = total_ghg_crop_kgCO2e_per_t) +
  geom_boxplot(fill = "#2c7bb6", alpha = 0.7) +
  coord_flip() +
  labs(
    title = "Wheat - GHGE by country (kg CO2e/t)",
    x     = NULL,
    y     = "kg CO2e/t"
  ) +
  theme_minimal(base_size = 12)

# ── 4. GHGE by component ───────────────────────────────────────────────────────
wheat_compo  <- wheat_total  |>
  dplyr::select(dplyr::all_of(my_object_GHGE@traceability$id_cols),
                dplyr::matches("kgCO2e_per_t$")) |>
  tidyr::pivot_longer(cols = dplyr::matches("kgCO2e_per_t$"),
                      names_to  = "component",
                      values_to = "kgCO2e_per_t") |>
  dplyr::filter(component != "total_ghg_crop_kgCO2e_per_t") 

wheat_compo_summary <- wheat_compo|>
  dplyr::summarise(
    kgCO2e_per_t_mean = mean(kgCO2e_per_t, na.rm = TRUE),
    kgCO2e_per_t_sd   = sd(kgCO2e_per_t,   na.rm = TRUE),
    .by = c(component, COUNTRY)
  )

ggplot(wheat_compo_summary ) +
  aes(x = COUNTRY, fill = component) +
  # stacked bars
  geom_bar(
    aes(y = kgCO2e_per_t_mean),
    stat     = "identity",
    width    = 0.7,
    colour   = "white"
  ) +
  coord_flip() +
  scale_fill_brewer(palette = "Set2") +
  labs(
    title = "Wheat - Mean GHGE by component and country (kg CO2e/t)",
    x     = NULL,
    y     = "kg CO2e/t",
    fill  = "Component"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")



# ── 5. Summary table ───────────────────────────────────────────────────────────
wheat_compo_summary  |>
  dplyr::mutate(
    `Mean +/- SD (kg CO2e/t)` = sprintf("%.1f +/- %.1f", kgCO2e_per_t_mean, kgCO2e_per_t_sd)
  ) |>
  dplyr::select(COUNTRY, component, `Mean +/- SD (kg CO2e/t)`) |>
  tidyr::pivot_wider(names_from = COUNTRY, values_from = `Mean +/- SD (kg CO2e/t)`) |>
  kable(caption = "Wheat GHGE by component and country (FADN2Footprint estimate)") |>
  kable_styling(bootstrap_options = c("striped", "hover", "condensed"), full_width = FALSE)
```

- 

### Total Greenhouse Gas Emissions from Livestock Products

Total greenhouse gas emissions associated with livestock products were
estimated at the farm × year × livestock category level by aggregating
direct herd emissions and feed-related emissions, then allocating the
total impact to individual outputs (milk, meat, eggs) using economic
allocation ratios.

#### Step 1 — Emission Sources

##### Direct Herd Emissions

Three emission sources were computed at the livestock category level:

- **Enteric fermentation CH₄**: methane emissions from digestive
  processes;
- **Manure management CH₄**: methane emissions from manure storage and
  treatment;
- **Manure management N₂O**: direct N₂O emissions, N₂O from
  volatilisation, and indirect N₂O from leaching.

##### Feed-Related Emissions

Feed-related GHG impacts (kg CO₂-eq) were estimated from the crop-level
footprints of feed crops, summarised per farm × year × livestock
category. Feed emissions were aggregated as area-weighted means of GHG
intensity (kg CO₂-eq ha⁻¹) across feed crops, then converted to totals
by multiplying intensity by feed area.

##### Aggregation

All emission components were summed to obtain the total livestock
category-level GHG footprint:

``` math
ghg_{livestock} = ghg_{feed} + CH_4^{enteric} + CH_4^{MM} + N_2O_d^{MM} + N_2O_G^{MM} + N_2O_L^{MM}
```

where $`MM`$ denotes manure management, $`d`$ direct emissions, $`G`$
gas from volatilization, and $`L`$ leaching and run-off.

#### Step 2 — Allocation to Products

##### Economic Allocation to Outputs

Livestock activities generate multiple co-products (e.g., milk and meat
from cull cows). To attribute emissions to individual outputs, we use
economic allocation ratios based on the relative economic value of each
output:

``` math
r_{alloc,p} = \frac{TO_p}{\sum_p TO_p}
```

where $`TO_p`$ is the economic output value of product $`p`$ for a given
livestock category. When accounting for off-farm animals (pseudo-herd),
the economic allocation was extended to combine on-farm and off-farm
herd outputs ([Method
article](https://sarah-huet.github.io/FADN2Footprint/articles/articles/method-footprint-models.html#sec-method-econ-alloc)).

##### Cow Milk

For farms with a dairy cattle activity and positive milk production,
total herd emissions were allocated to milk using the economic
allocation ratio. GHG intensities were then expressed as:

``` math
ghg_{per\,ha} = \frac{ghg_{component} \times r_{alloc}}{A_{feed}}
```

``` math
ghg_{per\,t} = \frac{ghg_{component} \times r_{alloc}}{Q_{milk}}
```

where $`A_{feed}`$ is the total feed area (ha) and $`Q_{milk}`$ is the
milk production (t yr⁻¹). These intensity indicators were computed for
each emission component and for the total.

#### Limitations

Allocation to meat and egg outputs is currently reserved for future
implementation. Only cow milk is fully implemented at this stage. XX ?
Pourquoi ? Le rapport coût/bénef me semble aller dans le sens d’une
inclusion dès maintenant.

## Biodiversity impact

### The BVI model

This work is based on the Biodiversity Value Increment (BVI) implemented
by Lindner et al. (2022, 2019). The BVI is not an empirical measurement
of biodiversity (e.g., richness, abundance, extinction risk) but rather
a unit-less index of the biodiversity quality, reflecting the
naturalness of an ecosystem. Natural ecosystems have a BVI equal to 1,
and artificialised areas (e.g. building, parking lot) have a BVI equal
to 0. The BVI reflects the pressure put by agricultural practices on
biodiversity (i.e., the lowest the BVI, the highest the biodiversity
quality and the more intact the biophysical integrity of the considered
ecosystem). It assesses the incremental impact on biodiversity of
agricultural practices implemented at both the plot level and adjacent
semi-natural elements, incorporating land use type (natural ecosystem,
permanent grassland, or arable land), landscape effects, and farming
intensity. BVIAS retains the BVI model’s principle that optimal
biodiversity exists in natural ecosystems, while the actual biodiversity
value of a plot depends on the intensity of the implemented practices,
within land-use-specific ranges (i.e., the biodiversity value range of
arable land differs from the grassland one). To obtain a single
biodiversity value, the input practice values cross four steps. First,
each practice value is normalized between 0 and 1, on the 95th
percentile of the practice values: practice values equaling zero are
normalized at 0, while practice values at the 95th percentile or above
are normalized at 1; hence a normalized intensity of 0.5 corresponds to
half the 95th percentile. Second, normalized practice intensities are
translated into a biodiversity value through a practice-specific
response function. Third, practices are aggregated into a unique
unit-less biodiversity value (BVLU) using a weighted average. While
Lindner et al. (2022) equally weights all practices, here weights are
based on the relative importance of each practice in driving
biodiversity loss (see next paragraph on calibration). Fourth, BVIAS
projects the biodiversity value within the land-use-specific range to
obtain a per hectare biodiversity value (BVIha). Considering yields,
BVIAS also allows the estimation of an impact at different product
functional units (e.g., per ton, per kcal).

The present BVIAS model extends the BVI framework originally chosen by
ADEME for environmental labeling (Lindner et al., 2022) in two main
ways: the input farming practices and the parameter calibration. Instead
of three (Lindner et al., 2022), BVIAS evaluates nine key farming
practices affecting biodiversity: nitrogen fertilizer use (quantity and
quality), hedge density, livestock density, plant protection agents,
ground cover duration, tillage, field size, and crop diversity (the
latter six applying only to arable land and livestock density applying
only to grassland). Instead of being retrieved from a life cycle
inventory (Lindner et al., 2022), each practice intensity is here
derived from FADN and LPIS data (Section 3), hence relying on a large
farm dataset (e.g., \> 7,500 farms for French FADN in 2020).

Furthermore, in BVIAS, we calibrate each model parameter based on in
situ data sourced from the literature, proceeding in two steps (Section
A.2.2). First, we define the boundaries of the land-use specific ranges
in our modeling framework by retrieving plant species richness of nine
land use archetypes (Gallego-Zamorano et al., 2022; Section A.2.2.1 and
Table A5). Secondly, we calibrate the practice specific response
functions constants and aggregation weights, using the optim function of
base R (R Core Team, 2023) to reduce the distance from one of the ratio
between our results and the results retrieved from the literature,
reflecting the abundance or richness of many taxa from several life
kingdoms (Beketov et al., 2013; Sánchez-Bayo and Wyckhuys, 2019; Sirami
et al., 2019; Tuck et al., 2014; Vallé et al., 2023; Section A.2.2.2 and
A.2.2.3; Table A6).

## Water footprint

WORK IN PROGRESS
