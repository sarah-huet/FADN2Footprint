# Calculate Nitrogen Fertilization for Crops and Grasslands

This function estimates the nitrogen (N) fertilization applied to crops
and grasslands based on FADN and farming practices surveys (EPK). It
considers both mineral and organic N fertilization, taking into account
organic farming practices and livestock presence on farms.

## Usage

``` r
f_n_ferti(object, overwrite = FALSE)
```

## Arguments

- object:

  An object of class `FADN2Footprint`. This object should contain farm
  data, crop data, input data, and farm-level organic certification
  status.

- overwrite:

  Logical (default FALSE). If FALSE and cached results exist, the
  function returns the cached object and no recomputation is performed.
  If TRUE, existing cached GHGE results are ignored and computations are
  re-run.

## Value

A data frame containing estimated nitrogen fertilization values for each
crop on each farm. The columns include:

- `id_cols`: Farm identifier(s) as defined in
  `object@traceability$id_cols`.

- `ORGANIC`: A logical value indicating if the farm is certified organic
  (TRUE) or not (FALSE).

- `FADN_code_letter`: The FADN crop code.

- `area_ha`: The area in hectares for the specific crop.

- `N_ferti`: Total nitrogen fertilization in tons of N per hectare (kg N
  ha-1).

- `N_ferti_min`: Mineral nitrogen fertilization in tons of N per hectare
  (kg N ha-1).

- `N_ferti_org`: Organic nitrogen fertilization in tons of N per hectare
  (kg N ha-1).

## Details

The function performs the following key steps:

1.  **Data Validation**: Checks if the input `object` is of class
    `FADN2Footprint`.

2.  **EPK Averages**: Retrieves average N fertilization (mineral and
    organic) from the EPK (French Farming Practices Surveys; stored in
    `data_extra$PKGC_N_ferti` and
    `data_extra$PKGC_N_ferti_org_thresholds`) 2017 dataset, assigning
    these averages to crops based on FADN codes. It accounts for organic
    certification, setting mineral N to zero for organic farms.

3.  **EPK Organic Thresholds**: Fetches thresholds for organic N
    fertilization from EPK data, which are used to cap N application on
    organic farms based on livestock.

4.  **Reference Value Combination**: Combines EPK averages and
    thresholds to create a reference table (`EPK_ref`) for N
    fertilization. It handles missing crop-specific values by using
    species averages or overall national averages.

5.  **Livestock N Excretion**: Calls a helper function `f_n_excr` to
    estimate the total N excreted from livestock on each farm.

6.  **Data Joining**: Merges farm, crop, input, organic certification,
    EPK reference values, and livestock N excretion data.

7.  **N Fertilization Estimation**: Calculates theoretical N
    fertilization based on EPK averages and farm area (stored in
    `data_extra$PKGC_N_ferti`). It then estimates actual N fertilization
    (`N_ferti`) considering:

    - **Mineral N**: Applied based on theoretical values, but set to 0
      for organic farms.

    - **Organic N**: Determined by livestock N excretion. If livestock
      is present, the amount of N excreted is used, capped by estimated
      EPK N thresholds (minimum and maximum; stored in
      `data_extra$PKGC_N_ferti_org_thresholds`). If no livestock is
      present, the average organic N input for farms that do not produce
      manure is used.

8.  **Output Formatting**: Selects and returns the relevant N
    fertilization variables. Messages are printed to the console to
    inform about the number of farms falling into different livestock
    categories (no livestock, not enough, too much, sufficient).

## References

EPK: Ministère De L’Agriculture - SSP, 2019. Pratiques culturales sur
les grandes cultures - 2017.
[doi:10.34724/CASD.56.3033.V1](https://doi.org/10.34724/CASD.56.3033.V1)
