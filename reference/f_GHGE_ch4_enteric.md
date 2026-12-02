# Calculate CH4 Emissions from Enteric Fermentation

Estimates methane (CH4) emissions from enteric fermentation for cattle,
sheep, and goats using IPCC Tier 2 methodology (IPCC 2006, 2019
Refinements). The function follows a three-step approach:

1.  Retrieval of the observed herd structure from the `FADN2Footprint`
    object.

2.  Estimation of livestock feed intake (both on-farm produced and
    purchased feed).

3.  Calculation of total CH4 emissions from enteric fermentation,
    converted to CO2 equivalents using the global warming potential
    (GWP) of CH4.

## Usage

``` r
f_GHGE_ch4_enteric(object, overwrite = FALSE, ...)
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
  `` `object@traceability$id_cols` `` (e.g., farm ID, year, NUTS2
  region).

- FADN_code_letter:

  `character`. FADN livestock category code.

- species:

  `character`. Livestock species (`"cattle"`, `"sheep"`, or `"goats"`).

- Qobs:

  `numeric`. Observed number of animals (heads).

- CH4_enteric_kgCO2e_livcat:

  `numeric`. Total CH4 emissions from enteric fermentation expressed in
  kg CO2 equivalents per year.

## Details

### Cattle (Tier 2)

For cattle, the methane conversion factor is estimated using two
complementary IPCC methods:

- **Ym method** (methane conversion factor, \\ Emission factors are
  derived from IPCC Table 10.12 and differentiated by livestock category
  (dairy cows by milk productivity level, other cattle by digestibility
  of feed). The emission factor is computed as: \$\$EF\_{Ym} = \frac{GE
  \times (Y_m / 100)}{55.65}\$\$ where \\GE\\ is the gross energy intake
  (MJ head\\^{-1}\\ yr\\^{-1}\\), \\Y_m\\ is the methane conversion
  factor (\\ is the energy content of methane (IPCC Equation 10.21).

- **MY method** (methane yield, g CH4 kg DMI\\^{-1}\\): Emission factors
  are derived from IPCC Table 10.12, similarly differentiated by
  livestock category. The emission factor is computed as: \$\$EF\_{MY} =
  DMI \times \frac{MY}{1000}\$\$ where \\DMI\\ is the dry matter intake
  (kg head\\^{-1}\\ yr\\^{-1}\\) and \\MY\\ is the methane yield (g CH4
  kg DMI\\^{-1}\\) (IPCC Equation 10.21A).

Total cattle CH4 emissions are estimated using the Ym method (Equation
10.21): \$\$CH4\_{enteric} = Q\_{obs} \times EF\_{Ym}\$\$ Note: The MY
method (Equation 10.21A) is calculated but not used in the final output.

### Sheep (Tier 2)

For sheep, a fixed methane conversion factor \\Y_m = 6.7\\\\ (IPCC Table
10.13) is used with the Ym method (IPCC Equation 10.21): \$\$EF\_{Ym} =
\frac{GE \times (Y_m / 100)}{55.65}\$\$ \$\$CH4\_{enteric} = Q\_{obs}
\times EF\_{Ym}\$\$

### Goats (Tier 2)

For goats, a fixed methane conversion factor \\Y_m = 5.5\\\\ (IPCC Table
10.13) is used with the Ym method (IPCC Equation 10.21): \$\$EF\_{Ym} =
\frac{GE \times (Y_m / 100)}{55.65}\$\$ \$\$CH4\_{enteric} = Q\_{obs}
\times EF\_{Ym}\$\$

### Swine (Tier 1)

For swine, a default emission factor of 1.25 kg CH4 head\\^{-1}\\
yr\\^{-1}\\ is used (IPCC Table 10.10), and total CH4 emissions are
estimated as: \$\$CH4\_{enteric} = Q\_{obs} \times EF\$\$

### Poultry (Tier 1)

For poultry, enteric fermentation emissions are considered negligible
under IPCC guidelines, and total CH4 emissions are set to zero.

### CO2 equivalents conversion

All CH4 emissions are converted to CO2 equivalents using the GWP
coefficient stored in
[`GWP`](https://sarah-huet.github.io/FADN2Footprint/reference/GWP.md).

## Note

- Digestibility values (DE\\ and 10A.2.

- Dairy cow milk productivity thresholds used to assign Ym and MY values
  follow IPCC Table 10.12 guidelines. Differentiation by Neutral
  Detergent Fibre (NDF, \\

- Pigs and poultry are currently not included in this function, as their
  enteric fermentation emissions are negligible under IPCC guidelines.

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

[`f_feed_onfarm`](https://sarah-huet.github.io/FADN2Footprint/reference/f_feed_onfarm.md),
[`f_feed_offfarm`](https://sarah-huet.github.io/FADN2Footprint/reference/f_feed_offfarm.md),
[`GWP`](https://sarah-huet.github.io/FADN2Footprint/reference/GWP.md),
[`FADN2Footprint`](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-class.md)
