# Calculate N2O Emissions from Managed Soils

Estimates direct and indirect nitrous oxide (N2O) emissions from managed
soils (cropland and grassland) following IPCC Tier 2/3 methodology (IPCC
2006, 2019 Refinements), anchored on country-specific emission factors
reported to the UNFCCC. The function covers three emission pathways:

1.  **Direct N2O emissions** from synthetic fertilizers, organic
    amendments, crop residues, drained organic soils, and grazing animal
    excreta deposited on pastures (IPCC Eq. 11.2).

2.  **Indirect N2O emissions from atmospheric deposition** of NH3 and
    NOx volatilised from managed soils (IPCC Eq. 11.11).

3.  **Indirect N2O emissions from leaching and runoff** of N added to or
    mineralised in managed soils (IPCC Eq. 11.10).

All emission fluxes are converted to CO2-equivalents using
[`GWP`](https://sarah-huet.github.io/FADN2Footprint/reference/GWP.md).

## Usage

``` r
f_GHGE_n2o_msoils(object, overwrite = FALSE, return_components = FALSE, ...)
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
  calculation tables; N inputs are in kg N/year, raw N2O emissions in kg
  N2O/year, and CO2-equivalent emissions in kg CO2-eq/year. The activity
  table includes `crop_dm_fraction_imputed`, indicating whether the mean
  was substituted for a missing crop-specific fraction.

- ...:

  Additional arguments.

## Value

A [`tibble`](https://tibble.tidyverse.org/reference/tibble.html) with
one row per farm observation × crop category, containing:

- ...:

  Traceability identifier columns (`object@traceability$id_cols`).

- FADN_code_letter:

  `character`. FADN crop category code.

- species:

  `character`. Crop or forage species.

- land_use_type:

  `character`. Land use type (`"arable"` or `"grassland"`).

- N2O_d_kgCO2e:

  `numeric`. Direct N2O emissions from managed soils (kg CO2-eq
  yr\\^{-1}\\), from IPCC Eq. 11.2.

- N2O_ATD_kgCO2e:

  `numeric`. Indirect N2O emissions from atmospheric deposition of
  volatilised N (kg CO2-eq yr\\^{-1}\\), from IPCC Eq. 11.11.

- N2O_L_kgCO2e:

  `numeric`. Indirect N2O emissions from N leaching and runoff (kg
  CO2-eq yr\\^{-1}\\), from IPCC Eq. 11.10.

With `return_components = TRUE`, returns a list named `emissions`,
`activity`, `direct`, and `indirect`, instead of the tibble.

## Details

### Activity Data Assembly

Activity data are assembled by joining:

- Crop-level data (`object@crop`): area, yield, land use type, species.

- Nitrogen fertilization data from
  [`f_n_ferti`](https://sarah-huet.github.io/FADN2Footprint/reference/f_n_ferti.md):
  synthetic N (\\F\_{SN}\\) and organic N (\\F\_{ON}\\ or \\F\_{PRP}\\)
  per crop and farm.

- Country- and inventory-year-specific emission factors from UNFCCC
  submissions
  ([`UNFCCC_data`](https://sarah-huet.github.io/FADN2Footprint/reference/UNFCCC_data.md)`$EF_managed_soils`),
  matched by `Country_ISO_3166_1_A3` and `YEAR`. Missing values are
  replaced by the mean of available factors.

- IPCC crop-specific parameters (Tables 11.1 & 11.2) from
  [`data_extra`](https://sarah-huet.github.io/FADN2Footprint/reference/data_extra.md)`$IPCC_default_values`,
  matched via `condition_species`; generic values are applied when
  crop-specific parameters are absent.

- Crop dry matter fractions from the as-fed feed table. Whole-crop
  references are preferred; other feed crops use the crop-to-feed
  crosswalk, which may contain processed feeds. Broad categories use an
  unweighted mean of their matched feed entries. For example, the
  green-maize mapping uses grain maize and grassland mappings use
  dehydrated grass; their fractions may not represent the moisture of
  the harvested forage. For crops without a matching fraction, the
  unweighted mean of all available crop-category fractions is used,
  independently of the farm sample; this is a generic approximation.

### Nitrogen Input Variables

- \\F\_{SN}\\:

  Synthetic N applied (kg N yr\\^{-1}\\), from
  [`f_n_ferti`](https://sarah-huet.github.io/FADN2Footprint/reference/f_n_ferti.md).

- \\F\_{ON}\\:

  Organic N applied to arable soils (kg N yr\\^{-1}\\), from
  [`f_n_ferti`](https://sarah-huet.github.io/FADN2Footprint/reference/f_n_ferti.md);
  set to 0 for grassland.

- \\F\_{PRP}\\:

  N deposited by grazing animals on pasture (kg N yr\\^{-1}\\), taken as
  organic fertilisation of grassland; set to 0 for arable land.

- \\F\_{CR}\\:

  N in crop residues returned to soil (kg N yr\\^{-1}\\), estimated from
  above-ground (AGR) and below-ground (BGR) dry matter residues:
  \$\$AG\_{DM,T} = Crop_T \times Slope_T + Intercept_T\$\$ \$\$AGR_T =
  AG\_{DM,T} \times Area_T\$\$ \$\$BGR_T = (Crop_T + AG\_{DM,T}) \times
  RS_T \times Area_T \times Frac\_{renew,T}\$\$ \$\$F\_{CR} = AGR_T
  \times N\_{AG,T} + BGR_T \times N\_{BG,T}\$\$ Grasslands are assumed
  to be renewed every six years (\\Frac\_{renew} = 1/6\\); annual crops
  have \\Frac\_{renew} = 1\\.

- \\F\_{SOM}\\:

  N mineralised from soil organic matter following land use change (kg N
  yr\\^{-1}\\); currently set to 0 (TODO: integrate land use change
  module).

- \\F\_{OS}\\:

  Area of drained organic soils (ha); currently set to 0 (TODO: retrieve
  from FADN if available).

### Direct N2O Emissions (IPCC Eq. 11.2)

\$\$N_2ON_d = F\_{SN} \times EF\_{SN} + F\_{ON} \times EF\_{ON} +
F\_{CR} \times EF\_{CR} + F\_{SOM} \times EF\_{SOM} + F\_{OS} \times
EF\_{OS} + F\_{PRP} \times EF\_{PRP}\$\$ \$\$N_2O_d = N_2ON_d \times
\frac{44}{28}\$\$ \$\$ghg\_{N2O,d} = N_2O_d \times GWP\_{N_2O}\$\$
Country-specific emission factors (\\EF\_{SN}\\, \\EF\_{ON}\\,
\\EF\_{CR}\\, \\EF\_{SOM}\\, \\EF\_{OS}\\, \\EF\_{PRP}\\) are sourced
from UNFCCC submissions.

### Indirect N2O from Volatilisation (IPCC Eq. 11.11)

\$\$N_2ON\_{ATD} = \bigl(F\_{SN} \times Frac\_{GASF} + (F\_{ON} +
F\_{PRP}) \times Frac\_{GASM}\bigr) \times EF_4\$\$ \$\$N_2O\_{ATD} =
N_2ON\_{ATD} \times \frac{44}{28}\$\$ \$\$ghg\_{N2O,ATD} = N_2O\_{ATD}
\times GWP\_{N_2O}\$\$ Default values: \\Frac\_{GASF} = 0.11\\;
\\Frac\_{GASM} = 0.21\\ (IPCC Table 11.3). \\EF_4\\ is sourced from
UNFCCC submissions.

### Indirect N2O from Leaching and Runoff (IPCC Eq. 11.10)

\$\$N_2ON_L = (F\_{SN} + F\_{ON} + F\_{PRP} + F\_{CR} + F\_{SOM}) \times
Frac\_{leach,H} \times EF_5\$\$ \$\$N_2O_L = N_2ON_L \times
\frac{44}{28}\$\$ \$\$ghg\_{N2O,L} = N_2O_L \times GWP\_{N_2O}\$\$
Default values: \\Frac\_{leach,H} = 0.24\\; \\EF_5\\ is sourced from
UNFCCC submissions (IPCC Table 11.3).

## Note

- Mineralisation from soil organic matter (\\F\_{SOM}\\) and emissions
  from drained organic soils (\\F\_{OS}\\) are currently set to zero,
  pending integration with a land use change module.

- The fraction of manure deposited on pasture (\\F\_{PRP}\\) is
  currently approximated using organic fertilisation of grassland; a
  proper AWMS-based estimation is planned (TODO).

- Residue removal and burning are currently assumed to be zero
  (\\Frac\_{remove} = 0\\; \\Frac\_{burn} = 0\\).

- Copernicus-imputed forage yields are already dry matter. Other yields
  are treated as as-fed and converted using the mapped or mean dry
  matter fraction. A warning identifies crops using the mean.

- The \\\frac{44}{28}\\ ratio converts kg N2O-N to kg N2O.

## References

IPCC (2006). *2006 IPCC Guidelines for National Greenhouse Gas
Inventories, Volume 4: Agriculture, Forestry and Other Land Use, Chapter
11: N2O Emissions from Managed Soils, and CO2 Emissions from Lime and
Urea Application*. Eggleston H.S., Buendia L., Miwa K., Ngara T. and
Tanabe K. (eds). IGES, Japan.

IPCC (2019). *2019 Refinement to the 2006 IPCC Guidelines for National
Greenhouse Gas Inventories, Volume 4: Agriculture, Forestry and Other
Land Use, Chapter 11*. Calvo Buendia, E., Tanabe, K., Kranjc, A.,
Baasansuren, J., Fukuda, M., Ngarize, S., Osako, A., Pyrozhenko, Y.,
Shermanau, P. and Federici, S. (eds). IPCC, Switzerland.

## See also

[`f_n_ferti`](https://sarah-huet.github.io/FADN2Footprint/reference/f_n_ferti.md),
[`f_n_excr`](https://sarah-huet.github.io/FADN2Footprint/reference/f_n_excr.md),
[`f_GHGE_n2o_manure`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_n2o_manure.md),
[`UNFCCC_data`](https://sarah-huet.github.io/FADN2Footprint/reference/UNFCCC_data.md),
[`data_extra`](https://sarah-huet.github.io/FADN2Footprint/reference/data_extra.md),
[`GWP`](https://sarah-huet.github.io/FADN2Footprint/reference/GWP.md),
[`FADN2Footprint`](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-class.md)
