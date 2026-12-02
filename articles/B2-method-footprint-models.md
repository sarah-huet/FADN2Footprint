# Environmental Footprint Computation

### Functional units (per ha, per kg product, per farm, per €)

To estimate the impact of farm products, we follow life cycle analysis
(LCA) principles, prioritizing scope subdivision where possible and
allocation where necessary (European Commission, 2010). For all farm
products, the impact is expressed in the same unit (e.g., kg CO₂e, BVI
unit-less index), for different functional units: per hectare (kgCO₂e
ha⁻¹, BVI_(ha)), per ton (kgCO₂e t⁻¹, BVI_(t)), per kcal (kgCO₂e kcal⁻¹,
BVI_(kcal)), or per kg of protein (kgCO₂e kg protein⁻¹, BVI~kg
protein~).

### Allocation of footprints to farm products

For crops, footprints are estimated at the crop level (i.e., scope
subdivision) to obtain a impact value per hectare (kgCO₂e ha⁻¹,
BVI_(ha)) for each crop. The impact per ton of crop (kgCO₂e t⁻¹,
BVI_(t)) is then calculated by dividing the per hectare impact by the
yield of the considered crop in t/ha.

For animal products, we subdivide the scope to the herd involved in the
product of interest (e.g., dairy herd for milk production;
**?@sec-restrain-activities**) but apply economic allocation for
co-products from this herd (e.g., milk and cull cow meat from dairy
cattle). We assess the animal product impact in two steps:

1.  We estimate the total impact of the herd activity (e.g., milk
    production) as the sum of the per hectare impact of the feed given
    to the livestock activity (e.g., feed, including both farm-grown and
    externally sourced purchased feed, given to the dairy cows, heifers
    and calves involved in the milk production) *+ manure management and
    enteric fermentation*. The per hectare impact of both the on-farm
    and off-farm feed is estimated from the agricultural practices
    implemented to produce it (Section 3.4).

2.  We allocate the activity total impact among co-products in
    proportion to their economic value, aligning with standard LCA
    practices and reflecting their contribution to environmental impact
    (Koch and Salou, 2020). Then, we divide the total impact allocated
    to a co-product by the produced quantity of this co-product.

### Data sources and tiered approach

The package combines three types of input data:

1.  **Farm-specific variables recorded in FADN** (primary): animal
    inventories, crop areas and production, input amounts (synthetic
    fertiliser, energy, feed purchases), landscape variables (for the
    national version of the package).
2.  **Farm-specific variables estimated by FADN2Footprint** (secondary):
    feed dry matter and nitrogen intake, organic fertiliser quantities.
3.  **Country-specific parameters from UNFCCC national inventories or
    IPCC defaults** (fallback): animal waste management system (AWMS)
    distributions, emission factors (EF1–EF5), fraction parameters
    (Frac_gas_mm, Frac_leach, Frac_gas_f), volatile solid excretion and
    B₀ values.

------------------------------------------------------------------------

## Greenhouse gas emissions

The computation of greenhouse gas (GHG) emissions at farm level relies
on a combination of data sources and methodological frameworks
([Table 1](#tbl-ghg-sources)). IPCC 2006 Guidelines and 2019 Refinement
equations form the methodological backbone, covering enteric
fermentation (Ch. 10), manure management (Ch. 10), managed soils (Ch.
11), and indirect CO₂ emissions from energy use (Ch. 3).

[TABLE]

\(a\)

Table 1: GHG sources estimated from the FADN2Footprint package

### CH₄ Emissions from Enteric Fermentation

Methane (CH₄) emissions from enteric fermentation were estimated
following the IPCC Tier 2 methodology (IPCC 2006; IPCC 2019). The
estimation procedure consisted of three sequential steps:

1.  retrieval of the observed herd structure from farm accounting data
    ([Method
    article](https://sarah-huet.github.io/FADN2Footprint/articles/articles/practice-inference.html#sec-method-practices-herd-struct))

2.  estimation of livestock feed intake from both on-farm produced and
    purchased feed,

3.  calculation of total CH₄ emissions converted to CO₂ equivalents.

#### Cattle (Tier 2)

For cattle, emission factors are derived using IPCC Tier 2 approache,
drawing on IPCC Table 10.12 and differentiated by livestock category
(dairy cows by milk productivity level, other cattle by feed
digestibility). We use the methane conversion factor *Y*_(m) (%,
proportion of gross energy converted to CH₄), yielding an emission
factor (kg CH₄ head⁻¹ yr⁻¹) computed as (IPCC Equation 10.21):

``` math
EF = \frac{GE \times (Y_m / 100)}{55.65}
```

where *GE* is the annual gross energy intake (MJ head⁻¹ yr⁻¹;
**?@sec-method-practices-feed-qty-qlty**), *Ym* is the methane
conversion factor derived from IPCC, and *55.65 MJ kg⁻¹ CH₄* is the
energy content of methane. The feed-intake input is annual, so no
additional factor of 365 is applied in this implementation.

The total cattle CH₄ emission is calculated as:

``` math
CH_{4,enteric} = Q_{obs} \times EF
```

#### Sheep and Goats (Tier 2)

For sheep and goats, fixed methane conversion factors of *Y*_(m) = 6.7%
and *Y*_(m) = 5.5% were applied, respectively, (IPCC Table 10.13) using
the *Y*_(m) method (IPCC Equation 10.21):

``` math
EF_{Y_m} = \frac{GE \times (Y_m / 100)}{55.65}
```

``` math
CH_{4,enteric} = Q_{obs} \times EF_{Y_m}
```

#### Swine (Tier 1)

For swine, as suggested in the 2019 Refinements of the 2006 IPCC
Guidelines, we use a Tier 1 approach with a default emission factor that
we multiply by the number of animals to obtain the total methane
emission from swine.

#### Poultry

For poultry, no default emission factor exists in the 2019 Refinements
of the 2006 IPCC Guidelines, so we do not account for enteric
fermentation for poultry.

### CH₄ Emissions from Manure Management

Methane (CH₄) emissions from manure management were estimated for all
livestock categories following IPCC Tier 2/3 methodology (IPCC 2006;
IPCC 2019), anchored on country-specific parameters reported to the
UNFCCC. The estimation procedure consisted of five sequential steps:

1.  retrieval of the observed herd structure,

2.  estimation of livestock feed intake,

3.  retrieval of country-specific maximum methane producing capacity
    (B₀) from UNFCCC national inventory submissions (Table 3.B(a)s1),
    and calculation of daily VS excretion from feed intake using IPCC
    Equation 10.24,

4.  derivation of effective methane conversion factors (MCF) weighted by
    animal waste management system fractions (AWMS) per country and
    UNFCCC livestock category (Table 3.B(a)s2),

5.  calculation of CH₄ emission factors and total emissions converted to
    CO₂ equivalents.

#### Volatile Solid Excretion

Daily volatile solid (VS) excretion per animal was estimated following
IPCC Equation 10.24:

``` math
VS = \left(GE \times \left(1 - \frac{DE}{100}\right) + UE \times GE\right) \times \frac{1 - ASH}{18.45}
```

where *GE* is the gross energy intake (MJ head⁻¹ day⁻¹), *DE* is the
digestibility of feed (%), *UE* is the urinary energy fraction of gross
energy intake (default = 0.04 for ruminants, reduced to 0.02 for animals
fed ≥ 85% grain or for swine), *ASH* is the ash content of feed
expressed as a fraction of dry matter intake, and 18.45 is the
conversion factor for dietary GE per kg of dry matter (MJ kgDM⁻¹).

Digestibility values (*DE*%) are feed type-specific sourced from the New
Zealand Ministry of Primary Industries (2024) and weighted by livestock
population size at the country level. When country-specific values were
unavailable for a given UNFCCC livestock category, a cross-country
population-weighted mean was used as a fallback.

#### Country-Specific Parameters

Country-specific values of the maximum methane producing capacity (*B*₀,
m³ CH₄ kg⁻¹ VS) were retrieved from UNFCCC national inventory
submissions (Table 3.B(a)) and applied to the corresponding animal
categories within each country. In principle, *B*₀ varies not only with
species, but also diet. However, there is no obvious reference providing
diet-specific values for *B*₀.

The effective methane conversion factor, expressed as the
population-weighted sum of MCF × AWMS products across all manure
management systems (*S*) and climate regions (*k*), was pre-computed
from UNFCCC Table 3.B(a)s2:

``` math
\sum_{S,k} MCF_{S,k} \times AWMS_{T,S,k}
```

where *MCF*_(S,k) is the methane conversion factor (%) for manure
management system *S* in climate region *k*, and *AWMS*_(T,S,k) is the
fraction of manure from livestock category *T* handled under system *S*
in climate region *k*. For countries spanning multiple climate regions,
population-weighted averaging was applied across regions.

#### CH₄ Emission Factor

The annual CH₄ emission factor per animal was calculated following IPCC
Equation 10.23:

``` math
EF_T = VS_T \times 365 \times B_{o,T} \times 0.67 \times \sum_{S,k} MCF_{S,k} \times AWMS_{T,S,k}
```

where *EF*_(T) is the annual CH₄ emission factor for livestock category
*T* (kg CH₄ head⁻¹ yr⁻¹), *VS*_(T) is the daily volatile solid excretion
(kg VS head⁻¹ day⁻¹), 365 converts daily to annual excretion, *B*_(o,T)
is the maximum methane producing capacity (m³ CH₄ kg⁻¹ VS), and 0.67 is
the conversion factor from m³ CH₄ to kg CH₄.

#### Total CH4 Emissions from Manure Management

Total CH₄ emissions from manure management for each livestock category
were calculated as:

``` math
CH_{4,MM} = EF_T \times N_T
```

where *N*_(T) is the observed number of animals of category *T*
(*Q*_(obs)).

### N₂O Emissions from Manure Management

Nitrous oxide (N₂O) emissions from manure management were estimated for
all livestock categories following IPCC Tier 2/3 methodology
([**IPCC2006?**](#ref-IPCC2006); [**IPCC2019?**](#ref-IPCC2019)),
anchored on country-specific parameters reported to the UNFCCC. Three
emission pathways were considered: direct N₂O emissions, indirect N₂O
emissions from volatilization, and indirect N₂O emissions from leaching
and runoff. The estimation procedure consisted of three sequential
steps:

1.  retrieval of the observed herd structure enriched with IPCC and
    UNFCCC category codes and country ISO codes,

2.  estimation of nitrogen excretion per head and per livestock
    category, ({#sec-method-practices-Nferti}

3.  calculation of the three N₂O emission pathways converted to CO₂
    equivalents.

#### Nitrogen Excretion

Total nitrogen excretion ($`N_{ex}`$, kg N animal⁻¹ yr⁻¹) is derived
from the estimated feed composition following IPCC Guidelines.

#### Manure Management System Fractions

Country-, inventory-year-, and category-specific manure management
system (MMS) fractions ($`AWMS_{T,S}`$) were derived from UNFCCC
national inventory submissions (Table 3.B(a)s2,
`UNFCCC_data$table3Bas2`). Population-weighted MMS fractions were
computed per UNFCCC livestock category $`T`$, country, and inventory
year as:

``` math
AWMS_{T,S} = \frac{N_T \times AWMS_{T,S}^{raw}}{\sum_S N_T \times AWMS_{T,S}^{raw}}
```

where $`N_T`$ is the livestock population of category $`T`$ and
$`AWMS_{T,S}^{raw}`$ is the raw fraction of manure handled under
management system $`S`$ as reported in UNFCCC submissions.

#### Emission Pathways

##### Direct N₂O Emissions

Direct N₂O emissions from manure management were estimated following
IPCC Equation 10.25:

``` math
N_2O_{D,MM} = \sum_{T,S} N_T \times N_{ex,T} \times AWMS_{T,S} \times EF3_S \times \frac{44}{28}
```

where $`N_T`$ is the observed number of animals in livestock category
$`T`$ (`Qobs`), and $`EF3_S`$ is the direct N₂O emission factor for
manure management system $`S`$ (kg N₂O-N kg⁻¹ N). Emission factors were
taken directly from the country- and inventory-year-specific implied
emission factor (IEF) values reported in UNFCCC Table 3.B(b)
(`UNFCCC_data$table3Bb`). Missing factors use IPCC (2019), Volume 4,
Chapter 10, Table 10.21 (pp. 10.91-10.93), with one selected factor per
broad manure-management system:

- Solid storage: 0.010; dry lot: 0.020; pit storage below animal
  confinement: 0.002.
- Deep bedding: active mixing, 0.070. This cattle/swine factor is
  explicitly extrapolated to other non-poultry species.
- Liquid/slurry: natural crust or cover, 0.005.
- Composting: windrow, 0.005.
- Anaerobic digester: 0.0006; uncovered anaerobic lagoon and daily
  spread: 0.
- Other systems: assumed natural-aeration aerobic treatment, 0.010; this
  is a modelling assumption, not a universal IPCC factor for
  unclassified systems.
- Poultry solid storage and deep bedding: 0.001, using the
  poultry-manure factors with or without litter.

All factors are in kg N₂O-N per kg N handled. These subtype choices are
fallback assumptions, not inferred farm practices; reported country-year
factors, including zero, retain priority. Pasture/range/paddock and
manure burned for fuel or as waste have zero direct contribution in this
module because Table 10.21 assigns their emissions to managed soils,
fuel combustion, or waste incineration; this does not mean they have
zero total emissions. A positive manure allocation without a finite,
non-negative factor raises an explicit error rather than being omitted
from the sum. The ratio $`\frac{44}{28}`$ converts kg N₂O-N to kg N₂O.

##### Indirect N₂O Emissions from Volatilisation

Nitrogen lost through volatilisation of NH₃ and NO_(x) from manure
management systems was estimated following IPCC Equations 10.26 and
10.28. The amount of nitrogen volatilised was first calculated as:

``` math
N_{vol,MMS} = \sum_{T,S} N_T \times N_{ex,T} \times AWMS_{T,S} \times Frac_{gasMS,T,S}
```

where $`N_T`$ is the observed number of animals in livestock category
$`T`$ (`Qobs`), and $`Frac_{gasMS,T,S}`$ is the fraction of managed
manure nitrogen that volatilises as NH₃ and NO_(x) from management
system $`S`$ for livestock category $`T`$ (IPCC Table 10.22). The
resulting indirect N₂O emissions were then computed as:

``` math
N_2O_{G,mm} = N_{vol,MMS} \times EF_4 \times \frac{44}{28}
```

where $`EF_4`$ is the emission factor for N₂O from atmospheric
deposition of volatilised NH₃ and NO_(x) (IPCC Chapter 11, Table 11.3),
taken from IPCC default values.

##### Indirect N₂O Emissions from Leaching and Runoff

Nitrogen lost through leaching and runoff from manure management systems
was estimated following IPCC Equations 10.27 and 10.29. The amount of
nitrogen leached was first calculated as:

``` math
N_{leach,MMS} = \sum_{T,S} N_T \times N_{ex,T} \times AWMS_{T,S} \times Frac_{leachMS,T,S}
```

where $`N_T`$ is the observed number of animals in livestock category
$`T`$ (`Qobs`), and $`Frac_{leachMS,T,S}`$ is the fraction of managed
manure nitrogen lost through leaching and runoff from management system
$`S`$ for livestock category $`T`$ (IPCC Table 10.22), taken from IPCC
default values. The resulting indirect N₂O emissions were then computed
as:

``` math
N_2O_{L,mm} = N_{leach,MMS} \times EF_5 \times \frac{44}{28}
```

where $`EF_5`$ is the emission factor for N₂O from nitrogen leaching and
runoff (IPCC Chapter 11, Table 11.3), taken from IPCC default values.

#### Total N₂O Emissions from Manure Managements

Final results were returned at the farm × livestock category level,
disaggregated into the three emission pathways: $`N_2O_{D,MM}`$
(direct), $`N_2O_{G,mm}`$ (indirect volatilisation), and $`N_2O_{L,mm}`$
(indirect leaching), all expressed in kg CO₂-eq yr⁻¹.

### N₂O Emissions from Managed Soils

Direct and indirect nitrous oxide (N₂O) emissions from managed soils
(cropland and grassland) were estimated following IPCC Tier 2/3
methodology ([**IPCC2006?**](#ref-IPCC2006);
[**IPCC2019?**](#ref-IPCC2019)), anchored on country-specific emission
factors reported to the UNFCCC. Three emission pathways were considered:

- direct N₂O emissions from nitrogen inputs to managed soils,

- indirect N₂O emissions from atmospheric deposition of volatilised NH₃
  and NO_(x),

- indirect N₂O emissions from nitrogen leaching and runoff.

#### Activity Data Assembly

Activity data were assembled by joining crop-level information (area,
yield, land use type, species) with nitrogen fertilisation data and
country- and inventory-year-specific emission factors from UNFCCC
national inventory submissions, matched by country ISO code and survey
year. Missing emission-factor values were replaced by the mean of
available factors. IPCC crop-specific parameters (Tables 11.1 and 11.2)
were also joined; when crop-specific parameters could not be matched to
a given species, generic default values were applied.

#### Nitrogen Input Variables

Six nitrogen input variables were considered:

- **Synthetic nitrogen** ($`F_{SN}`$, kg N yr⁻¹): synthetic fertiliser
  nitrogen applied per crop and farm, estimated via the `f_n_ferti`
  function.

- **Organic nitrogen on arable soils** ($`F_{ON}`$, kg N yr⁻¹): organic
  fertiliser nitrogen applied to arable crops, estimated via
  `f_n_ferti`; set to zero for grassland.

- **Nitrogen deposited by grazing animals on pasture** ($`F_{PRP}`$, kg
  N yr⁻¹): approximated as the organic fertilisation of grassland from
  `f_n_ferti`; set to zero for arable land.

- **Crop residue nitrogen** ($`F_{CR}`$, kg N yr⁻¹): nitrogen in crop
  residues returned to soil, estimated from above-ground and
  below-ground dry matter residues using IPCC crop-specific regression
  parameters (Tables 11.1 and 11.2). Above-ground dry matter
  ($`AG_{DM,T}`$) was estimated as a linear function of crop yield:

``` math
AG_{DM,T} = Crop_T \times Slope_T + Intercept_T
```

Above-ground residue nitrogen and below-ground residue nitrogen were
then derived as:

``` math
AGR_T = AG_{DM,T} \times Area_T
```

``` math
BGR_T = (Crop_T + AG_{DM,T}) \times RS_T \times Area_T \times Frac_{renew,T}
```

``` math
F_{CR} = AGR_T \times N_{AG,T} + BGR_T \times N_{BG,T}
```

where $`RS_T`$ is the root-to-shoot ratio, $`N_{AG,T}`$ and $`N_{BG,T}`$
are the nitrogen contents of above-ground and below-ground residues
respectively, and $`Frac_{renew,T}`$ is the fraction of land renewed
annually. Grasslands were assumed to be renewed every six years
($`Frac_{renew} = 1/6`$), while annual crops had $`Frac_{renew} = 1`$.
Residue removal and burning were assumed to be zero
($`Frac_{remove} = 0`$; $`Frac_{burn} = 0`$).

- **Nitrogen mineralised from soil organic matter** ($`F_{SOM}`$, kg N
  yr⁻¹): nitrogen mineralised following land use change; currently set
  to zero, pending integration with a land use change module.

- **Drained organic soils** ($`F_{OS}`$, ha): area of drained organic
  soils; currently set to zero.

#### Direct N₂O Emissions

Direct N₂O emissions from managed soils were estimated following IPCC
Equation 11.2:

``` math
N_2O\text{-}N_d = F_{SN} \times EF_{SN} + F_{ON} \times EF_{ON} + F_{CR} \times EF_{CR} + F_{SOM} \times EF_{SOM} + F_{OS} \times EF_{OS} + F_{PRP} \times EF_{PRP}
```

``` math
N_2O_d = N_2O\text{-}N_d \times \frac{44}{28}
```

where $`EF_{SN}`$, $`EF_{ON}`$, $`EF_{CR}`$, $`EF_{SOM}`$, $`EF_{OS}`$,
and $`EF_{PRP}`$ are the direct N₂O emission factors (kg N₂O-N kg⁻¹ N)
for each nitrogen source, taken from the reported
implied-emission-factor column in UNFCCC Table 3.D. The ratio
$`\frac{44}{28}`$ converts kg N₂O-N to kg N₂O.

#### Indirect N₂O Emissions from Volatilisation

Nitrogen lost through volatilisation of NH₃ and NO_(x) from managed
soils was estimated following IPCC Equation 11.11:

``` math
N_2O\text{-}N_{ATD} = \left(F_{SN} \times Frac_{GASF} + (F_{ON} + F_{PRP}) \times Frac_{GASM}\right) \times EF_4
```

``` math
N_2O_{ATD} = N_2O\text{-}N_{ATD} \times \frac{44}{28}
```

where $`Frac_{GASF} = 0.11`$ is the fraction of synthetic fertiliser
nitrogen that volatilises as NH₃ and NO_(x), $`Frac_{GASM} = 0.21`$ is
the corresponding fraction for organic nitrogen amendments and grazing
deposits, and $`EF_4`$ is the emission factor for N₂O from atmospheric
deposition of volatilised nitrogen (UNFCCC Table 3.D).

#### Indirect N₂O Emissions from Leaching and Runoff

Nitrogen lost through leaching and runoff from managed soils was
estimated following IPCC Equation 11.10:

``` math
N_2O\text{-}N_L = (F_{SN} + F_{ON} + F_{PRP} + F_{CR} + F_{SOM}) \times Frac_{leach,H} \times EF_5
```

``` math
N_2O_L = N_2O\text{-}N_L \times \frac{44}{28}
```

where $`Frac_{leach,H} = 0.24`$ is the fraction of total nitrogen
additions that is lost through leaching and runoff in regions where
leaching occurs, and $`EF_5`$ is the emission factor for N₂O from
nitrogen leaching and runoff (UNFCCC Table 3.D).

#### Total N₂O Emissions from Managed Soils

Final results were returned at the farm × crop level, disaggregated into
the three emission pathways: $`N_2O_d`$ (direct), $`N_2O_{ATD}`$
(indirect volatilisation), and $`N_2O_L`$ (indirect leaching), all
expressed in kg CO₂-eq yr⁻¹.

### CO₂ emissions from On-Farm energy use

#### Fuel Combustion

Greenhouse gas emissions from the combustion of liquid fuels used on the
farm were estimated following IPCC stationary and mobile combustion
methodology ([**IPCC2006energy?**](#ref-IPCC2006energy)), using country-
and inventory-year-specific emission factors from UNFCCC national
inventory submissions. Factors are matched by country ISO code and
survey year.

##### Activity Data

On-farm fuel consumption was distinguished into two categories: - “motor
fuels” (diesel consumed by farm machinery and field operations), -
“heating fuels” consumed in farm buildings and livestock facilities.
Fuel quantities, expressed in both litres and megajoules (MJ), were
retrieved from the FADN, with the conversion from litres to MJ performed
during input parsing by
[`data_4FADN2Footprint()`](https://sarah-huet.github.io/FADN2Footprint/reference/data_4FADN2Footprint.md)
using a factor of 37.9 MJ/L.

##### Emission Factors

Country- and inventory-year-specific CO₂ emission factors
($`EF_{fuel,CO_2}`$, t CO₂ TJ⁻¹) were sourced from UNFCCC national
inventory submissions and matched by country ISO code and survey year.
Missing values are replaced by the mean of available factors in the
farm-joined data, so the fallback is weighted by farm rows rather than
being an unweighted European average. Emission factors were converted
from t CO₂ TJ⁻¹ to kg CO₂ MJ⁻¹ for calculation:

``` math
EF_{fuel,CO_2} \; [\text{kg CO}_2 \text{ MJ}^{-1}] = EF_{fuel,CO_2} \; [\text{t CO}_2 \text{ TJ}^{-1}] \times 10^{-3}
```

A single average emission factor was applied to both diesel and heating
fuels.

##### Emission Calculation

CO₂ emissions from fuel combustion were calculated separately for diesel
and heating fuels, then summed:

``` math
ghg_{diesel} = Q_{diesel,MJ} \times EF_{fuel,CO_2}
```

``` math
ghg_{heat} = Q_{heat,MJ} \times EF_{fuel,CO_2}
```

``` math
ghg_{fuels} = ghg_{diesel} + ghg_{heat}
```

where $`Q_{diesel,MJ}`$ and $`Q_{heat,MJ}`$ are the annual fuel
consumption for diesel and heating fuels respectively (MJ yr⁻¹), and
$`EF_{fuel,CO_2}`$ is the emission factor (kg CO₂ MJ⁻¹). All emissions
were expressed in kg CO₂-eq yr⁻¹. Only CO₂ emissions from direct
(scope 1) fuel combustion were estimated; CH₄ and N₂O emissions from
mobile combustion, which represent a minor contribution, and indirect
upstream emissions from fuel production were not included.

#### Electricity Consumption

Greenhouse gas emissions associated with on-farm electricity consumption
were estimated using country- and year-specific electricity emission
factors and EUROSTAT electricity prices.

##### Electricity Quantity Estimation

Since FADN reports electricity as an expenditure value (€) rather than a
physical quantity, electricity consumption in kWh was back-calculated
using national average electricity prices for non-household consumers
sourced from EUROSTAT (table NRG_PC_205,
[**EUROSTAT2024elec?**](#ref-EUROSTAT2024elec)):

``` math
elec_{kWh} = \frac{elec_V}{euro_{kWh}}
```

where $`elec_V`$ is the electricity expenditure reported in FADN (€
yr⁻¹) and $`euro_{kWh}`$ is the national average electricity price (€
kWh⁻¹), matched by country and survey year. When a country-year price
was unavailable, the mean of available EUROSTAT country-year prices was
used as fallback.

##### Emission Calculation

Total GHG emissions from electricity use were estimated as:

``` math
ghg_{elec} = elec_{kWh} \times EF_{elec}
```

where $`EF_{elec}`$ is the country- and year-specific electricity
emission factor (kg CO₂-eq kWh⁻¹), reflecting the carbon intensity of
the national electricity grid (Bastos et al., 2024). When a country-year
factor was unavailable, the mean factor across available European
countries for that year was substituted. If no factors were available
for that year, the mean across all available country-year factors was
used.

Emissions were expressed in kg CO₂-eq yr⁻¹ at the whole-farm level.
Allocation of electricity emissions to specific farm activities (crops
or livestock) was not performed at this stage but handled downstream
using economic allocation keys.

### GHG Emissions from Mineral Fertiliser Production

Upstream greenhouse gas emissions associated with the production of
mineral (synthetic) nitrogen fertilisers applied on the farm were
estimated following a life cycle assessment approach (scope 3).

#### Emission Factor

A single average emission factor covering the full supply chain of
nitrogen fertiliser production — including energy use and process
emissions — was applied:

``` math
EF_{ferti,prod} = 4.572 \; \text{kg CO}_2\text{-eq kg}^{-1} \text{ N}
```

This value was sourced from JRC Table 47
([**Edwards2019?**](#ref-Edwards2019)). While this average factor may
overestimate emissions for urea-based fertilisers and underestimate them
for ammonium nitrate, it is consistent with the review by
([**Walling2020?**](#ref-Walling2020)), which accounts for recent
innovations in European fertiliser production.

#### Emission Calculation

Emissions from mineral fertiliser production were calculated at the crop
level as:

``` math
ghg_{ferti,prod} = N_{ferti,min} \times EF_{ferti,prod}
```

where $`N_{ferti,min}`$ (kg N yr⁻¹) is the mineral nitrogen applied per
crop and farm, estimated by the `f_n_ferti` function. Only mineral
nitrogen fertilisers ($`F_{SN}`$) were considered; emissions from
organic fertiliser production were attributed to the livestock system of
origin and were not double-counted. Field-level N₂O emissions from
fertiliser application were estimated separately (see N₂O from managed
soils).

### Conversion to CO₂ Equivalents

CH₄ and N₂O mass emissions, expressed in kg gas yr⁻¹, were multiplied by
their respective global warming potentials (GWP) from Myhre, G., et al.
(2013), to obtain emissions expressed in kg CO₂-eq yr⁻¹. Where the
underlying emission factor is per head, it is first multiplied by the
number of animals.

------------------------------------------------------------------------

## Biodiversity impact

Biodiversity footprint is computed through the BVIAS model. The BVIAS
model extends the BVI framework originally chosen by ADEME for
environmental labeling (Lindner et al., 2022) and have been used in a
study comparing the effect of Food Quality Schemes on the biodiversity
impact of wheat and milk production (ref Huet).

### BVIAS model

To aggregate the impact of farming practices into a synthetic
biodiversity value, the BVIAS model first considers their normalized
intensity values in the interval \[0,1\]. To exclude possible outliers,
the 95th percentile of observed intensity is set as the function maximum
limit (i.e., a threshold above which values are truncated). The
contribution to the biodiversity value of each practice is then
calculated by applying a response function specific to each parameter
[Equation 1](#eq-BVC).

``` math
BVC_{i,l,v}= \gamma_{l,v} + \epsilon_{l,v} \cdot \exp(- \frac{ |(x_{i,l,v}^{\delta_{l,v}} - \beta_{l,v}) ^{\alpha_{l,v}}| }{2\sigma_{l,v}^{\alpha_{l,v}}})
 \qquad(1)
```

where $`BVC`$ is the biodiversity value contribution (without dimension,
1 = maximum contribution of practice, 0 = minimum contribution) of a
practice v for each observation $`i`$ in a land use type $`l`$, $`x`$ is
the normalized practice intensity, and
$`[\alpha, \beta, \delta, \epsilon, \gamma, \sigma]`$ are the
contribution function constants. Whereas the original BVI model uses a
simple average of BVCs to calculate the land use specific biodiversity
value (BVLU), BVIAS rescales the BVC values before aggregation,
separately for each practice $`v`$ and land-use type $`l`$:

``` math
BVC^{scaled}_{i,l,v} = \frac{BVC_{i,l,v} - \min_i(BVC_{i,l,v})}{\max_i(BVC_{i,l,v}) - \min_i(BVC_{i,l,v})}
```

The minimum and maximum are calculated across observations in the
current sample, so the rescaled values can change when the sample
changes. If this rescaling is non-finite at normalized intensity $`x=0`$
or $`x=1`$, the endpoint score is set according to the response
direction: 0 then 1 for increasing functions, and 1 then 0 for
decreasing functions.

BVIAS then relies on a weighted average of the rescaled BVC values
([Equation 2](#eq-BVLU), where $`z`$ is the practice weight), based on
their relative importance as a driver of biodiversity loss
([Section 2.2](#sec-model-calibration)).

``` math
BV_{LU} = \frac{\sum_v z_{l,v} \cdot BVC^{scaled}_{i,l,v}}{\sum_v z_{l,v}}
 \qquad(2)
```

As mentioned above, $`BV_{LU}`$ is then projected into the range of
possible biodiversity values ($`[LU_{min,l};LU_{max,l}]`$) for this
particular land use type (i.e., arable or grassland), in order to obtain
a standardized biodiversity value ($`BV_{loc}`$;
[Equation 3](#eq-BVloc)). Unlike Lindner et al. (2019)’s seminal method,
we do not correct for possibly «more valuable biomes » (e.g., tropical
moist climate \> temperate moist climate). Finally, the impact on
biodiversity value (BVI) of one hectare is defined as
$`BVI_{ha} = 1 - BV_{loc}`$

``` math
BV_{loc,i,l} = LU_{min,l} + BV_{LU,i,l} \times (LU_{max,l} - LU_{min,l})
 \qquad(3)
```

### Model calibration according to literature

For each land use type (arable and grassland), three sets of parameters
must be calibrated: the range of possible $`BV_{loc}`$ values per
land-use, the parameters of functions used to calculate BVCs in
[Equation 1](#eq-BVC), and the weight of each practice when aggregating
BVCs into $`BV_{loc}`$. Because we define biodiversity as ecosystem
resilience and well function, we select large-scale studies or
meta-analysis which can constrain these sets of parameters based on taxa
that correspond well to this definition, namely large umbrella species
(vertebrates), aquatic species of neighboring streams which concentrate
landscape effects, pollinators and the wild plants that support them,
etc. Symmetrically, we exclude studies focused on soil microorganisms.
While soils are, of course, a very valuable resource for farmers, we
argue this is not the biodiversity primarily targeted by a policy such
as environmental labeling for three main reasons. First, soil
biodiversity has only a secondary impact on the well-being of others
(other than the farmer himself), especially for impacts not taken into
account in other components of environmental labeling (e.g., erosion).
This contrasts with the impact of practices on birds or pollinators that
strongly penalize third parties. Second, soil communities are more
resilient, have a much lower equilibrium state recovery time than
above-ground communities and are enhanced by practice having detrimental
impact on other species at landscape level (i.e., manure input). Even if
they disappear from a field (which does not happen, even in the desert,
there are soil communities), they remain present in the field or forest
next door and would quickly recolonize the field. Moreover, no species
“below-ground” is part of the red lists of IUCN, only above-ground
species have been listed as endangered, threatened or extinct (IUCN,
2025). Third, the impact of agricultural practices on soil communities
is highly idiosyncratic and limited at the plot scale or even infra. In
order to calibrate our model, we compare estimated biodiversity levels
with in situ measurements identified in the literature. These in situ
measurements serve as references and we adjust the three sets of
parameters in order to minimize the distance between our results and the
in situ measurements selected. The range of possible $`BV_{loc}`$ are
derived on the wild plants abundance and diversity reported by
Gallego-Zamorano et al. (2022) (@tbl-land-use-BV). The two other sets of
parameters are calibrated to minimize the average distance between our
results and literature values on plants, birds, bees, butterflies,
hoverflies, carabids, spiders, bats, bush-crickets, other arthropods and
microbes (Beketov et al., 2013; Sánchez-Bayo and Wyckhuys, 2019; Sirami
et al., 2019; Tuck et al., 2014; Vallé et al., 2023)
(@tbl-practice-BVloc). This calibration step uses the optim function
from the R base package (R Core Team, 2023).

#### Levels of biodiversity in different land use types

To compare the levels of biodiversity of different land use types, we
base our analysis on Gallego-Zamorano et al. (2022) who estimated the
richness in plant species according to nine archetypes of land use in
relation to the richness in plant species in a natural space. We define
the equivalent of each archetype in our modeling framework
([Table 2](#tbl-land-use-BV)).

| Land use archetypes (Gallego-Zamorano et al., 2022) | Equivalent in our modeling framework | Plant species richness relative to primary vegetation |
|----|----|----|
| Pasture, Minimal-intensity use (P-M) | BVLU upper bound for grasslands (BVLU,P,ha,max) | 0.92 (P-M average)¹ |
| Pasture, Light- and high-intensity use (P-LH) | Pastures with all variables at the median of our grassland sample | 0.57 (95% CI: 0.44-0.76) |
|  | BVLU lower bound for grasslands (BVLU,P,ha,min) | 0.44 (P-LH lower bound)² |
| Cropland, Minimal-intensity use (C-M) | BVLU upper bound for croplands (BVLU,C,ha,max) | 0.52 (C-M average)¹ |
| Cropland, High-intensity use (C-H) | Croplands with all variables at the median of our arable sample | 0.32 (95% CI: 0.23-0.44) |
|  | BVLU lower bound for cropland (BVLU,C,ha,min) | 0.23 (C-H lower bound)² |
| ¹ For minimal-intensity archetypes, the observed variability is due to the idiosyncrasy of biodiversity rather than the variability of the intensity of practices: we therefore choose the average as the limit. |  |  |
| ² For high-intensity archetypes, variability is due to the variability of intensity of practices rather than the idiosyncrasies of biodiversity: we therefore choose the lower limit as maximum intensity of practice. |  |  |

\(a\)

Table 2: Calibration by land use type.

#### Effect of practices on biodiversity level

| Archetypes | Taxa considered | Biodiversity component | Geographical area | Equivalent in our modeling framework | Expected result from literature |
|----|----|----|----|----|----|
| Low VS maximum use of pesticides (Beketov et al., 2013) | Stream invertebrates | Richness | Germany, France and Australia | @eq-ES_pesticides¹ | 0.35 |
| Few VS maximum nitrogen inputs (Sánchez-Bayo and Wyckhuys, 2019) | Entomofauna | Abundance and Richness | Worldwide | @eq-ES_nitrogen | Same effect size than pesticides |
| High crop diversity with 3 crop types sampled VS low crop diversity with 1 crop type sampled (Sirami et al., 2019) | Plants, bees, butterflies, hoverflies, carabids, spiders, and birds | Richness | France, United Kingdom, Germany, Spain and Canada | @eq-ES_shannon | 0.18 |
| Small VS large mean field size (Sirami et al., 2019) |  |  |  | @eq-ES_MFS | 0.05 |
| High VS low density of small woody features (Vallé et al., 2023) | Birds, bats and bush-crickets |  | France | @eq-ES_SNC | 0.20 |
| Organic VS conventional wheat & grassland (Tuck et al., 2014) | Arthropods, birds, microbes and plants |  | Europe and North America | @eq-ES_org_conv³ | 0.30 (wheat) & 0.15 (grassland) |
| ¹ In our modeling framework, the best translation of a landscape with few pesticides as described in Beketov et al. (2013) is an average landscape with half-grassland and half-crop with few pesticides. |  |  |  |  |  |
| ² Nitrogen fertilization impact assumed to be equal to pesticide impact, according to Sánchez-Bayo and Wyckhuys (2019). |  |  |  |  |  |
| ³ Ratio of predictions after matching procedure for structural characteristics of farms (simple matching). |  |  |  |  |  |

\(a\)

Table 3: Literature values and references for the practice effect size
calibration of the BVIAS model.

``` math
\frac{ \frac{BV_{loc,P,ha} ( \textrm{pesticide use } 5^{th} \textrm{ percentile, other variable medians} ) + BV_{loc,C,ha} \textrm{pesticide use } 5^{th} \textrm{ percentile, other variable medians} ) }{2} - BV_{loc,C,ha} ( \textrm{pesticide use } 95^{th} \textrm{ percentile, other variable medians} ) }{ \frac{ BV_{loc,P,ha} ( \textrm{pesticide use } 5^{th} \textrm{ percentile, other variable medians} ) + BV_{loc,C,ha} ( \textrm{pesticide use } 5^{th} \textrm{ percentile, other variable medians} ) }{ 2 } }
 \qquad(4)
```

``` math
\frac{\frac{BV_{loc,P,ha} (\textrm{nitrogen input } 5^{th} \textrm{ percentile, other variable medians}) + BV_{loc,C,ha} ( \textrm{nitrogen input } 5^{th} \textrm{ percentile, other variable medians})}{2} - BV_{loc,C,ha} ( \textrm{nitrogen input } 95^{th} \textrm{ percentile, other variable medians})}{\frac{BV_{loc,P,ha} ( \textrm{nitrogen input } 5^{th} \textrm{ percentile, other variable medians}) + BV_{loc,C,ha} ( \textrm{nitrogen input } 5^{th} \textrm{ percentile, other variable medians})}{2}}
 \qquad(5)
```

``` math
\frac{ BV_{loc,ha}(\textrm{Shannon index } 75^{th} \textrm{ percentile of farms with 3 crops, other variable medians}) - BV_{loc,ha} (\textrm{Shannon index } 25^{th} \textrm{ percentile of farms with 1 crops, other variable medians})}{BV_{loc,ha}(\textrm{Shannon index } 75^{th} \textrm{ percentile of farms with 3 crops, other variable medians})}
 \qquad(6)
```

``` math
\frac{ BV_{loc,ha}(\textrm{hedge density } 75^{th} \textrm{ percentile, other variable medians}) - BV_{loc,ha} (\textrm{hedge density } 25^{th} \textrm{ percentile, other variable medians})}{BV_{loc,ha}(\textrm{hedge density } 75^{th} \textrm{ percentile, other variable medians})}
 \qquad(7)
```

``` math
\frac{ BV_{loc,ha}(\textrm{mean field size } 25^{th} \textrm{ percentile, other variable medians}) - BV_{loc,ha} (\textrm{mean field size } 75^{th} \textrm{ percentile, other variable medians})}{BV_{loc,ha}(\textrm{mean field size } 25^{th} \textrm{ percentile, other variable medians})}
 \qquad(8)
```

``` math
\frac{ BV_{loc,ha}(\textrm{organic soft wheat}) - BV_{loc,ha}(\textrm{conventional soft wheat})}{BV_{loc,ha}(\textrm{organic soft wheat})}
 \qquad(9)
```

##### Within-field practices

In the absence of a meta-analysis of the effect of pesticides on taxa
and “essential” functional groups (pollinators, vertebrates), we use
aquatic invertebrates as a benchmark whose diversity is reduced by
27-42% in an environment with high pesticide use (Beketov et al., 2013).
This is consistent with the use of ecofreshwater toxicity for weighting
estimated inputs of pesticides in our model ([Pesticide Use
section](https://sarah-huet.github.io/FADN2Footprint/articles/method_practices.html#sec-method-pesticides)).
We consider that within-field practices of nitrogen fertilization and
pesticide application have comparable effects on biodiversity.
Pesticides are as often implicated in the causes of biodiversity loss as
fertilization (Sánchez-Bayo and Wyckhuys, 2019).

##### Landscape effects

To compare the effects of mean field size and crop diversity, we relied
on Sirami et al. (2019), one of the only studies that provides effect
sizes for these two variables ([Table 3](#tbl-practice-BVloc)). To
compare the effects of hedges we use (Vallé et al., 2023) which estimate
the effect of small woody features ([Table 3](#tbl-practice-BVloc)). To
retrieve the average percentile corresponding to the breaking point and
the average effect size of the predicted species diversity (Simpson
index) of the three taxa, we used WebPlotDigitizer (version 5.2) to
calculate the area under the density curve and retrieve breaking point
Simpson index value (see sheet “valle_2023_WebPlotDigitizer” in Appendix
C, Huet et al., 2026).

##### Comparison of labels

The effect of organic farming on biodiversity has been examined by
numerous studies whose results have been aggregated in a meta-analysis
comparing in situ measurements of species richness between organic and
conventional agriculture (Tuck et al., 2014). We take the observed
differences to calibrate the model ([Table 3](#tbl-practice-BVloc)).

##### The case of grassland

In our modeling framework, the effect of tillage, pesticides, crop
diversity, and mean field size on grassland biodiversity is considered
negligeable and therefore null grassland weights are assigned to these
metrics.

#### Model calibration

First, the range of possible biodiversity values (in which BVLU is
projected for normalization) for each land use type (arable and
grassland) are defined as in Gallego-Zamorano et al. (2022)
([Table 2](#tbl-land-use-BV)). Secondly, the set of response function
parameters (BVCi,l,v, see Section 4.1) and the aggregation weights for
each type of land use are calibrated (separately for arable and
grassland). The calibration pursues the objective of minimizing the
fourth power of the distance from one of the ratio between our predicted
values and the target values of [Table 2](#tbl-land-use-BV) (average
croplands and grasslands) and [Table 3](#tbl-practice-BVloc):

- Initially, the functional forms of the responses are taken from
  Lindner et al. (2019). Unlike initial Lindner’s method (2022) that
  aggregates variables by averaging them, the variable weights used for
  their aggregation are assigned manually such that their value
  corresponds to the effect size of variables listed in the literature
  ([Table 3](#tbl-practice-BVloc)), with a minimum weight of 0.05 (for
  the negative effect sizes and the variables not listed in the
  literature).

- Then, both the functional forms of the responses (all constants except
  epsilon and gamma, which modulates the response range, and beta which
  define the variation direction; see code available online) and the
  aggregation weights are calibrated using the basic optim function of R
  (R Core Team, 2023)

- Note that the effect size of each variable (or its relative
  importance) results from the combination of both weights and
  functional forms. In principle, a very “responsive” functional form
  combined with low weight can confer the same importance as a very
  “flat” functional form combined with high weight.

------------------------------------------------------------------------

## Water consumption & pollution

WORK IN PROGRESS
