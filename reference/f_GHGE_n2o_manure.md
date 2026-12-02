# Calculate N2O Emissions from Manure Management

Estimates direct and indirect nitrous oxide (N2O) emissions from manure
management for all livestock categories using IPCC Tier 2/3 methodology
(IPCC 2006, 2019 Refinements), anchored on country-specific parameters
reported to the UNFCCC. The function follows a three-step approach:

1.  Retrieval of the observed herd structure from the `FADN2Footprint`
    object, enriched with IPCC and UNFCCC category codes and country ISO
    codes.

2.  Estimation of livestock nitrogen excretion per head and per
    livestock category via
    [`f_n_excr`](https://sarah-huet.github.io/FADN2Footprint/reference/f_n_excr.md).

3.  Calculation of three N2O emission pathways from manure management,
    converted to CO2-equivalents using
    [`GWP`](https://sarah-huet.github.io/FADN2Footprint/reference/GWP.md).

## Usage

``` r
f_GHGE_n2o_manure(object, overwrite = FALSE, return_components = FALSE, ...)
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

- return_components:

  Logical (default FALSE). If TRUE, return emissions and diagnostic
  calculation tables; N quantities are in kg N/year, raw N2O emissions
  in kg N2O/year, and CO2-equivalent emissions in kg CO2-eq/year.

- ...:

  Additional arguments.

## Value

A [`tibble`](https://tibble.tidyverse.org/reference/tibble.html) with
one row per farm observation × livestock category, containing:

- ...:

  Traceability identifier columns (`object@traceability$id_cols`).

- FADN_code_letter:

  `character`. FADN livestock category code.

- species:

  `character`. Livestock species (e.g., `"cattle"`, `"swine"`,
  `"poultry"`).

- Qobs:

  `numeric`. Observed number of livestock heads (annual average).

- N2O_D_MM_kgCO2e:

  `numeric`. Direct N2O emissions from manure management (kg CO2-eq
  yr\\^{-1}\\), from IPCC Eq. 10.25.

- N2O_G_mm_kgCO2e:

  `numeric`. Indirect N2O emissions from atmospheric deposition of
  volatilised NH3 and NOx (kg CO2-eq yr\\^{-1}\\), from IPCC Eqs. 10.26
  & 10.28.

- N2O_L_mm_kgCO2e:

  `numeric`. Indirect N2O emissions from nitrogen leaching and runoff
  (kg CO2-eq yr\\^{-1}\\), from IPCC Eqs. 10.27 & 10.29.

With `return_components = TRUE`, returns a list named `emissions`,
`direct`, `volatilisation`, and `leaching`, instead of the tibble.

## Details

### Nitrogen Excretion

Total nitrogen excretion (\\N\_{ex}\\, kg N yr\\^{-1}\\) per livestock
category is estimated by
[`f_n_excr`](https://sarah-huet.github.io/FADN2Footprint/reference/f_n_excr.md)
and joined across all livestock species. When species-specific outputs
differ in column structure, only common columns are retained before
row-binding.

### Manure Management System (MMS) Fractions

Country-, year-, and category-specific MMS fractions (\\AWMS\_{T,S}\\)
are derived from UNFCCC submission data
([`UNFCCC_data`](https://sarah-huet.github.io/FADN2Footprint/reference/UNFCCC_data.md)`$table3Bas2`).
Population-weighted MMS fractions are computed per UNFCCC livestock
category, country, and inventory year: \$\$AWMS\_{T,S} = \frac{N_T
\times AWMS\_{T,S}^{raw}} {\sum_S N_T \times AWMS\_{T,S}^{raw}}\$\$

### Emission Pathways

#### 1. Direct N2O Emissions (IPCC Eq. 10.25)

\$\$N_2O\_{D,MM} = \sum\_{T,S} N\_{ex,T} \times AWMS\_{T,S} \times EF3_S
\times \frac{44}{28}\$\$ where \\EF3_S\\ is the direct N2O emission
factor for MMS \\S\\ (kg N2O-N kg\\^{-1}\\ N), sourced from UNFCCC
submissions
([`UNFCCC_data`](https://sarah-huet.github.io/FADN2Footprint/reference/UNFCCC_data.md)`$table3Bb`),
with defaults from IPCC (2019), Table 10.21, used when reported values
are absent. The broad MMS categories use active-mixing deep bedding
(0.070), covered/crusted liquid systems (0.005), windrow composting
(0.005), and natural-aeration treatment for `mms_other` (0.010).
Applying the cattle/swine deep-bedding factor to other non-poultry
species is an explicit extrapolation, not an IPCC species-specific
default. Poultry solid storage and deep bedding use the poultry-manure
factor (0.001). Pasture deposits and manure burned for fuel or as waste
have no direct emission contribution in this module; Table 10.21 assigns
their emissions to managed soils, fuel combustion, or waste
incineration. A positive MMS allocation without a finite, non-negative
factor raises an error rather than being silently omitted.

#### 2. Indirect N2O from Volatilisation (IPCC Eqs. 10.26 & 10.28)

Nitrogen lost through volatilisation of NH3 and NOx: \$\$N\_{vol,MMS} =
\sum\_{T,S} N\_{ex,T} \times AWMS\_{T,S} \times Frac\_{gasMS,T,S}\$\$
Resulting indirect N2O emissions: \$\$N_2O\_{G,mm} = N\_{vol,MMS} \times
EF_4 \times \frac{44}{28}\$\$ where \\Frac\_{gasMS,T,S}\\ (IPCC Table
10.22) and \\EF_4\\ (IPCC Chapter 11, Table 11.3) are taken from IPCC
default values. Species mapping for \\Frac\_{gasMS}\\ follows:
`LCOWDAIR` → dairy cattle; other cattle; swine; poultry; all others →
other animals.

#### 3. Indirect N2O from Leaching (IPCC Eqs. 10.27 & 10.29)

Nitrogen lost through leaching and runoff: \$\$N\_{leach,MMS} =
\sum\_{T,S} N\_{ex,T} \times AWMS\_{T,S} \times Frac\_{leachMS,T,S}\$\$
Resulting indirect N2O emissions: \$\$N_2O\_{L,mm} = N\_{leach,MMS}
\times EF_5 \times \frac{44}{28}\$\$ where \\Frac\_{leachMS,T,S}\\ (IPCC
Table 10.22) and \\EF_5\\ (IPCC Chapter 11, Table 11.3) are taken from
IPCC default values.

### Conversion to CO2-equivalents

All N2O fluxes are converted to kg CO2-eq using the global warming
potential for N2O stored in
[`GWP`](https://sarah-huet.github.io/FADN2Footprint/reference/GWP.md)`[["N20"]]`.

## Note

- Direct manure-management emission factors use reported UNFCCC implied
  emission factors for the matching country and inventory year.

- A quality-check routine comparing estimated parameters (VS, Bo,
  weighted MCF × AWMS, and EF) against UNFCCC-reported values is work in
  progress (`WIP`).

- The \\\frac{44}{28}\\ ratio converts kg N2O-N to kg N2O.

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

## See also

[`f_n_excr`](https://sarah-huet.github.io/FADN2Footprint/reference/f_n_excr.md),
[`f_GHGE_ch4_manure`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_ch4_manure.md),
[`f_GHGE_n2o_msoils`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_n2o_msoils.md),
[`UNFCCC_data`](https://sarah-huet.github.io/FADN2Footprint/reference/UNFCCC_data.md),
[`GWP`](https://sarah-huet.github.io/FADN2Footprint/reference/GWP.md),
[`FADN2Footprint`](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-class.md)
