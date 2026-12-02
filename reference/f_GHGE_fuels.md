# Calculate GHG Emissions from On-Farm Fuel Combustion

Estimates greenhouse gas (GHG) emissions from the combustion of liquid
fuels used on the farm, covering diesel (machinery and field operations)
and heating fuels (buildings and facilities). Emission factors are
country- and inventory-year-specific, sourced from UNFCCC national
inventory submissions, following IPCC stationary and mobile combustion
methodology.

## Usage

``` r
f_GHGE_fuels(object, account_pseudoherd = FALSE, overwrite = FALSE, ...)
```

## Arguments

- object:

  An object of class
  [`FADN2Footprint`](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-package.md).

- account_pseudoherd:

  Logical, default FALSE. When TRUE, pseudo-herd animals (inferred from
  feed flows rather than directly observed) are included in the emission
  calculation. Currently reserved for future implementation.

- overwrite:

  Logical (default FALSE). If FALSE and cached results exist, the
  function returns the cached object and no recomputation is performed.
  If TRUE, existing cached GHGE results are ignored and computations are
  re-run.

- ...:

  Additional arguments.

## Value

A [`tibble`](https://tibble.tidyverse.org/reference/tibble.html) with
one row per farm observation, containing:

- ...:

  Traceability identifier columns (`object@traceability$id_cols`).

- diesel_l:

  `numeric`. Diesel consumption (litres yr\\^{-1}\\).

- heating_fuels_l:

  `numeric`. Heating fuel consumption (litres yr\\^{-1}\\).

- diesel_MJ:

  `numeric`. Diesel consumption (MJ yr\\^{-1}\\).

- heating_fuels_MJ:

  `numeric`. Heating fuel consumption (MJ yr\\^{-1}\\).

- EF_fuel_CO2:

  `numeric`. CO2 emission factor for fuel combustion (t CO2
  TJ\\^{-1}\\), from UNFCCC submissions.

- EF_fuel_CO2_kgCO2MJ:

  `numeric`. CO2 emission factor converted to kg CO2 MJ\\^{-1}\\.

- ghg_diesel_kgCO2e:

  `numeric`. GHG emissions from diesel combustion (kg CO2-eq
  yr\\^{-1}\\).

- ghg_heat_fuel_kgCO2e:

  `numeric`. GHG emissions from heating fuel combustion (kg CO2-eq
  yr\\^{-1}\\).

- ghg_all_fuels_kgCO2e:

  `numeric`. Total GHG emissions from all fuel combustion (kg CO2-eq
  yr\\^{-1}\\).

## Details

### Activity Data

Fuel consumption is retrieved from `object@input` and expressed in both
litres and megajoules (MJ). The conversion from litres to MJ is assumed
to be performed upstream (see
[`infer_practices`](https://sarah-huet.github.io/FADN2Footprint/reference/infer_practices.md)):

- `diesel_l`, `diesel_MJ`: diesel consumption for farm machinery and
  field operations.

- `heating_fuels_l`, `heating_fuels_MJ`: heating fuel consumption for
  farm buildings and livestock facilities.

### Emission Factors

Country-specific CO2 emission factors (\\EF\_{fuel,CO2}\\, t CO2
TJ\\^{-1}\\) are sourced from UNFCCC submissions
([`UNFCCC_data`](https://sarah-huet.github.io/FADN2Footprint/reference/UNFCCC_data.md)`$EF_fuel`)
and matched by `Country_ISO_3166_1_A3` and `YEAR`. Missing values are
replaced by the mean of available factors in the farm-joined data, so
the fallback is weighted by farm rows rather than being an unweighted
European average.

Emission factors are converted to kg CO2 MJ\\^{-1}\\ for calculation:
\$\$EF\_{fuel,CO2} \\ \[\text{kg CO}\_2 \text{ MJ}^{-1}\] =
EF\_{fuel,CO2} \\ \[\text{t CO}\_2 \text{ TJ}^{-1}\] \times 10^{-3}\$\$

### Emission Calculation

\$\$ghg\_{diesel} = Q\_{diesel,MJ} \times EF\_{fuel,CO2}\$\$
\$\$ghg\_{heat} = Q\_{heat,MJ} \times EF\_{fuel,CO2}\$\$
\$\$ghg\_{fuels} = ghg\_{diesel} + ghg\_{heat}\$\$

## Note

- A single average emission factor is applied to both diesel and heating
  fuels. Differentiated factors by fuel type (e.g., gas oil vs. natural
  gas) may be implemented in future versions.

- Only CO2 emissions from fuel combustion are currently estimated. CH4
  and N2O emissions from mobile combustion represent a minor
  contribution and are not yet included.

- Indirect (upstream) emissions from fuel production are not included
  here; this function covers direct (scope 1) combustion emissions only.

## References

IPCC (2006). *2006 IPCC Guidelines for National Greenhouse Gas
Inventories, Volume 2: Energy, Chapter 2: Stationary Combustion* and
*Chapter 3: Mobile Combustion*. Eggleston H.S., Buendia L., Miwa K.,
Ngara T. and Tanabe K. (eds). IGES, Japan.

UNFCCC (2023). *National Inventory Submissions 2023*.
<https://unfccc.int/ghg-inventories-annex-i-parties/2023>

## See also

[`f_GHGE_elec`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_elec.md),
[`f_GHGE_crops`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_crops.md),
[`UNFCCC_data`](https://sarah-huet.github.io/FADN2Footprint/reference/UNFCCC_data.md),
[`infer_practices`](https://sarah-huet.github.io/FADN2Footprint/reference/infer_practices.md),
[`FADN2Footprint`](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-class.md)
