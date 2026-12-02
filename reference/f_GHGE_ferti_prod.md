# Calculate GHG Emissions from Mineral Fertiliser Production

Estimates the upstream greenhouse gas (GHG) emissions associated with
the production of mineral (synthetic) nitrogen fertilisers applied on
the farm, following a life cycle assessment (LCA) approach (scope 3).
Emission factors are sourced from the JRC (Edwards et al., 2019).

## Usage

``` r
f_GHGE_ferti_prod(object, overwrite = FALSE)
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

## Value

A [`tibble`](https://tibble.tidyverse.org/reference/tibble.html) with
one row per farm observation × crop category, containing:

- ...:

  Traceability identifier columns (`object@traceability$id_cols`).

- FADN_code_letter:

  `character`. FADN crop category code.

- ghg_ferti_prod_kgCO2e:

  `numeric`. GHG emissions from mineral fertiliser production (kg CO2-eq
  yr\\^{-1}\\).

## Details

### Emission Factor

A single average emission factor for nitrogen fertiliser supply is
applied: \$\$EF\_{ferti,prod} = 4{,}571.9 \\ \text{g CO}\_2\text{-eq
kg}^{-1} \text{N} = 4.572 \\ \text{kg CO}\_2\text{-eq kg}^{-1}
\text{N}\$\$ sourced from JRC Table 47 (Edwards et al., 2019), which
covers the full supply chain of N fertiliser production including energy
use and process emissions.

### Calculation

\$\$ghg\_{ferti,prod} = N\_{ferti,min} \times EF\_{ferti,prod}\$\$ where
\\N\_{ferti,min}\\ (kg N yr\\^{-1}\\) is the mineral nitrogen applied
per crop and farm, estimated by
[`f_n_ferti`](https://sarah-huet.github.io/FADN2Footprint/reference/f_n_ferti.md).

## Note

- The emission factor is an average across all mineral N fertiliser
  types. It may overestimate emissions for urea-based fertilisers and
  underestimate them for ammonium nitrate (AN), but is consistent with
  the review of Walling & Vaneeckhaute (2020), accounting for recent
  innovations in Europe reducing the carbon content of AN fertilisers.

- Only mineral N fertilisers (\\F\_{SN}\\) are considered here.
  Emissions from organic fertiliser production are attributed to the
  livestock system of origin and are not double-counted.

- This function covers fertiliser production emissions only. Field-
  level N2O emissions from fertiliser application are estimated
  separately in
  [`f_GHGE_n2o_msoils`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_n2o_msoils.md).

## References

Edwards, R., Padella, M., Giuntoli, J., Koeble, R., O'Connell, A.,
Bulgheroni, C. and Marelli, L. (2019). *Definition of Input Data to
Assess GHG Default Emissions from Biofuels in EU Legislation, Version
1d*. JRC Science for Policy Report. Publications Office of the European
Union, Luxembourg. [doi:10.2760/69179](https://doi.org/10.2760/69179)

Walling, E. and Vaneeckhaute, C. (2020). Greenhouse gas emissions from
inorganic and organic fertilizer production and use: A review of
emission factors and their variability. *Journal of Environmental
Management*, 276, 111211.
[doi:10.1016/j.jenvman.2020.111211](https://doi.org/10.1016/j.jenvman.2020.111211)

## See also

[`f_n_ferti`](https://sarah-huet.github.io/FADN2Footprint/reference/f_n_ferti.md),
[`f_GHGE_n2o_msoils`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_n2o_msoils.md),
[`f_GHGE_crops`](https://sarah-huet.github.io/FADN2Footprint/reference/f_GHGE_crops.md),
[`FADN2Footprint`](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-class.md)
