# Calculate CH4 Emissions from Manure Management

Estimates methane (CH4) emissions from manure management for all
livestock categories using IPCC Tier 2/3 methodology (IPCC 2006, 2019
Refinements), anchored on country-specific parameters reported to the
UNFCCC. The function follows a five-step approach:

1.  Retrieval of the observed herd structure from the `FADN2Footprint`
    object, enriched with IPCC and UNFCCC category codes and country ISO
    codes.

2.  Estimation of livestock feed intake (both on-farm produced and
    purchased feed), including dry matter (DM), digestibility (DE),
    gross energy (GE), crude protein (CP), and ash content (see
    [`f_herd_feed`](https://sarah-huet.github.io/FADN2Footprint/reference/f_herd_feed.md)).

3.  Calculation of volatile solid (VS) excretion rates per animal per
    day

4.  Collection of country-specific maximum methane producing capacity
    (Bo) from UNFCCC national submissions (Table 3.B(a)s1).

5.  Derivation of effective methane conversion factors (MCF) weighted by
    animal waste management system fractions (AWMS) per country and
    UNFCCC livestock category (Table 3.B(a)s2).

6.  Calculation of CH4 emission factors (IPCC Equation 10.23) and total
    emissions, converted to CO2 equivalents using the GWP of CH4.

## Usage

``` r
f_GHGE_ch4_manure(object, overwrite = FALSE, ...)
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

- ...:

  Additional arguments.

## Value

A [`tibble`](https://tibble.tidyverse.org/reference/tibble.html)
containing one row per farm-livestock category combination, with the
following columns:

- ...:

  Traceability identifier columns as defined in
  `object@traceability$id_cols` (e.g., farm ID, year, NUTS2 region).

- FADN_code_letter:

  `character`. FADN livestock category code.

- species:

  `character`. Livestock species.

- Qobs:

  `numeric`. Observed number of animals (heads).

- CH4_MM_kgCO2e_livcat:

  `numeric`. Total CH4 emissions from manure management expressed in kg
  CO2 equivalents per year.

## Details

### Volatile Solid Excretion (Equation 10.24)

Volatile solid excretion per animal per day is estimated as: \$\$VS =
\left(GE \times \left(1 - \frac{DE}{100}\right) + UE\_{GE}\right) \times
\frac{1 - ASH}{18.45}\$\$ where:

- \\GE\\ = gross energy intake (MJ head\\^{-1}\\ day\\^{-1}\\) (see
  [`f_herd_feed`](https://sarah-huet.github.io/FADN2Footprint/reference/f_herd_feed.md))

- \\DE\\ = digestibility of feed (\\

- \\UE\_{GE}\\ = urinary energy as a dimensionless fraction is set to
  0.04 by default (IPCC 2019, Eq. 10.24). It is reduced to 0.02 for
  swine, or for any livestock category whose concentrate feed share (dry
  matter basis) is ≥ 85% of the total diet, following the IPCC guidance
  for grain-fed animals. The concentrate share is computed from the
  detail-level feed intake table (`feed_type == "feed_concent"`).

- \\ASH\\ = ash content of feed as a fraction of dry matter intake,
  estimated from feed composition data

- 18.45 = conversion factor for dietary GE per kg of dry matter (MJ
  kg\\^{-1}\\)

### CH4 Emission Factor from Manure Management (Equation 10.23)

\$\$EF_T = VS_T \times 365 \times B\_{o,T} \times 0.67 \times
\sum\_{S,k} MCF\_{S,k} \times AWMS\_{T,S,k}\$\$ where:

- \\EF_T\\ = annual CH4 emission factor for livestock category \\T\\ (kg
  CH4 head\\^{-1}\\ yr\\^{-1}\\)

- \\VS_T\\ = daily volatile solid excretion for livestock category \\T\\
  (kg VS head\\^{-1}\\ day\\^{-1}\\)

- \\B\_{o,T}\\ = maximum methane producing capacity for livestock
  category \\T\\ (m\\^3\\ CH4 kg\\^{-1}\\ VS), weighted by population
  size across UNFCCC animal subcategories

- 0.67 = conversion factor from m\\^3\\ CH4 to kg CH4

- \\MCF\_{S,k}\\ = methane conversion factor for manure management
  system \\S\\ in climate region \\k\\ (\\

- \\AWMS\_{T,S,k}\\ = fraction of livestock category \\T\\'s manure
  handled using management system \\S\\ in climate region \\k\\
  (dimensionless)

The term \\\sum\_{S,k} MCF\_{S,k} \times AWMS\_{T,S,k}\\ is pre-computed
using population and climate allocations from Table 3.B(a)s1 and
management system shares and MCF values from Table 3.B(a)s2. The
reported system shares are percentages of the total animal-subcategory
population, so they are converted to within-region shares before
weighting by regional population.

### Total Emissions

\$\$CH4\_{MM} = EF_T \times N_T\$\$ where \\N_T\\ is the observed number
of animals of category \\T\\.

### CO2 Equivalents Conversion

All CH4 emissions are converted to CO2 equivalents using the GWP
coefficient stored in
[`GWP`](https://sarah-huet.github.io/FADN2Footprint/reference/GWP.md).

## Note

- Country-specific Bo, VS, MCF, AWMS, and DE values are sourced from
  UNFCCC national inventory submissions compiled in
  [`UNFCCC_data`](https://sarah-huet.github.io/FADN2Footprint/reference/UNFCCC_data.md).

- Climate region allocation currently follows the country-level
  assignment in UNFCCC national submissions. Multi-climate-region
  countries are handled by population-weighted averaging. Adaptation for
  overseas territories or sub-national climate regions is not yet
  implemented (TODO).

- An all-zero climate allocation is replaced by the average climate
  distribution of other FADN categories in the same country and year.
  Allocations are normalized to 100\\ for a positive management-system
  share, or missing population sizes, make the country-year factor
  unavailable. Missing MCF x AWMS factors use the preceding year's
  factor for the same country and FADN category, or the mean for other
  countries in the same year and category. A warning is issued when a
  factor remains unavailable.

- Digestibility (DE) values fall back to a cross-country
  population-weighted mean when country-specific UNFCCC submissions are
  unavailable for a given UNFCCC livestock category.

- Quality checks comparing estimated VS, Bo, sum_MCF_AWMS, and EF values
  against UNFCCC reported values are included as internal comments for
  validation purposes.

&nbsp;

- The urinary energy fraction \\UE\_{GE}\\ is currently hardcoded to
  0.02 for swine and 0.04 for all other livestock categories; the
  IPCC-recommended adjustment to 0.02 for animals fed ≥ 85\\ is not yet
  implemented.

- The ash content is derived from feed composition data via the column
  `Ash_p100` (percentage), converted to a fraction
  (`ASH = Ash_p100 / 100`).

- Gross energy is originally retrieved from the feed module as
  `GE_MJ_anim` (MJ animal\\^{-1}\\ yr\\^{-1}\\) and converted to daily
  units by dividing by 365.

- Digestibility `DE_pc` is expressed as a percentage and is divided by
  100 in the VS equation to match the IPCC fractional form.

- Country-specific Bo, VS, MCF, AWMS, and DE values are sourced from
  UNFCCC national inventory submissions compiled in
  [`UNFCCC_data`](https://sarah-huet.github.io/FADN2Footprint/reference/UNFCCC_data.md).

## References

IPCC (2006). *2006 IPCC Guidelines for National Greenhouse Gas
Inventories, Volume 4: Agriculture, Forestry and Other Land Use, Chapter
10: Emissions from Livestock and Manure Management*. Eggleston H.S.,
Buendia L., Miwa K., Ngara T. and Tanabe K. (eds). IGES, Japan.

IPCC (2019). *2019 Refinement to the 2006 IPCC Guidelines for National
Greenhouse Gas Inventories, Volume 4: Agriculture, Forestry and Other
Land Use, Chapter 10: Emissions from Livestock and Manure Management*.
Calvo Buendia, E., Tanabe, K., Kranjc, A., Baasansuren, J., Fukuda, M.,
Ngarize, S., Osako, A., Pyrozhenko, Y., Shermanau, P. and Federici, S.
(eds). IPCC, Switzerland.

UNFCCC National Inventory Submissions.
<https://unfccc.int/ghg-inventories-annex-i-parties/2023>

## See also

[`f_GHGE_ch4_enteric`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_ch4_enteric.md),
[`f_feed_onfarm`](https://sarah-huet.github.io/FADN2Footprint/reference/f_feed_onfarm.md),
[`f_feed_offfarm`](https://sarah-huet.github.io/FADN2Footprint/reference/f_feed_offfarm.md),
[`GWP`](https://sarah-huet.github.io/FADN2Footprint/reference/GWP.md),
[`UNFCCC_data`](https://sarah-huet.github.io/FADN2Footprint/reference/UNFCCC_data.md),
[`FADN2Footprint`](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-class.md)
