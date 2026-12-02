# Estimate GHG Emissions from On-Farm Electricity Consumption

Calculates the greenhouse gas (GHG) emissions associated with on-farm
electricity consumption, using country- and year-specific emission
factors and EUROSTAT electricity prices to convert expenditure data
(value) to physical quantities (kWh).

Since FADN reports electricity as an expenditure value (`IELE_V`, in
national currency) rather than a physical quantity, electricity
consumption in kWh is back-calculated using EUROSTAT national average
electricity prices (€ kWh\\^{-1}\\, source: EUROSTAT
[doi:10.2908/NRG_PC_205](https://doi.org/10.2908/NRG_PC_205) ).

## Usage

``` r
f_GHGE_elec(object, account_pseudoherd = FALSE, ...)
```

## Arguments

- object:

  An object of class
  [`FADN2Footprint`](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-package.md).

- account_pseudoherd:

  Logical, default FALSE. When TRUE, pseudo-herd animals (inferred from
  feed flows rather than directly observed) are included in the emission
  calculation. Currently reserved for future implementation.

- ...:

  Additional arguments.

## Value

A **list** with two tibble elements:

- total_GHGE_electricity:

  `tibble`. One row per farm (identified by the traceability columns).
  Columns include:  
  `elec_V` (electricity expenditure, €),  
  `euro_kWh` (national electricity price, € kWh⁻¹),  
  `elec_kWh` (estimated electricity consumption, kWh yr⁻¹),  
  `EF_elec` (electricity emission factor, kg CO₂‑eq kWh⁻¹),  
  `farm_ghg_elec_kgCO2e` (total electricity‑related GHG,
  kg CO₂‑eq yr⁻¹).

- alloc_GHGE_electricity:

  `tibble`. Same traceability identifiers plus output‑level variables
  (e.g., `activity`, `species`, `output`, `FADN_code_letter`,
  `FADN_code_letter_output`) and the column `ghg_elec_kgCO2e_output`,
  which is the electricity‑related GHG allocated to each output
  (kg CO₂‑eq yr⁻¹).

## Details

### Electricity Quantity Estimation

Electricity consumption is estimated as: \$\$elec\\kWh =
\frac{elec\\V}{euro\\kWh}\$\$ where:

- \\elec\\V\\ = electricity expenditure from FADN (`IELE_V`, in euros)

- \\euro\\kWh\\ = national average electricity price (€ kWh\\^{-1}\\),
  from EUROSTAT table `NRG_PC_205`, matched by country ISO code
  (`Country_ISO_3166_1_A3`) and survey year (`YEAR`)

When a country- and year-specific electricity price is missing, the mean
of available EUROSTAT country-year prices is used as a fallback.

### GHG Emission Estimation

Total GHG emissions from electricity use are estimated as:
\$\$ghg\\elec\\kgCO2e = elec\\kWh \times EF\_{elec}\$\$ where
\\EF\_{elec}\\ is the country- and year-specific electricity emission
factor (kg CO2-eq kWh\\^{-1}\\ = t CO2 MWh\\^{-1}\\), sourced from
[`EF_electricity`](https://sarah-huet.github.io/FADN2Footprint/reference/EF_electricity.md).

When a country- and year-specific emission factor is missing, the mean
across available European factors for that year is used. If no factors
are available for that year, the mean across all available country-year
factors is used.

## Note

- Allocation of electricity emissions to specific farm activities (crops
  or livestock) is not performed within this function; it is handled
  downstream in
  [`f_GHGE_crops`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_crops.md)
  and
  [`f_GHGE_herd`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_herd.md)
  using economic allocation keys.

- The FADN variable `IELE_V` represents total farm electricity
  expenditure and does not distinguish between end-uses.

- If no finite price or emission-factor reference values are available,
  the function stops with an error rather than returning emissions with
  missing fallback inputs.

## References

EUROSTAT (2024). *Electricity prices for non-household consumers —
bi-annual data (from 2007 onwards)*. Table `NRG_PC_205`.
[doi:10.2908/NRG_PC_205](https://doi.org/10.2908/NRG_PC_205)

## See also

[`EF_electricity`](https://sarah-huet.github.io/FADN2Footprint/reference/EF_electricity.md),
[`EUROSTAT_elec_price`](https://sarah-huet.github.io/FADN2Footprint/reference/EUROSTAT_elec_price.md),
[`f_GHGE_fuels`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_fuels.md),
[`f_GHGE_crops`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_crops.md),
[`f_GHGE_herd`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_herd.md),
[`FADN2Footprint`](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-class.md)
