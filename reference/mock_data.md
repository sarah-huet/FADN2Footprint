# Create a mock (non-confidential) FADN dataset for testing FADN2Footprint

This script builds a shareable *mock* (anonymised / perturbed) dataset
from confidential raw FADN microdata so that users can test the
FADN2Footprint workflow without accessing real farm records.

The script:

1.  Loads the confidential dataset and a variable dictionary.

2.  Drops direct identifiers and keeps only variables required by the
    package.

3.  Pre-processes categorical variables by collapsing rare levels into
    `"Other"`.

4.  Pre-processes continuous variables via 1\\

5.  Draws a stratified weighted sample (20\\ excluding strata with too
    few farms.

6.  Adds random noise to continuous variables (Gaussian noise with SD =
    10\\ optionally enforcing non-negativity for variables whose minimum
    is 0 in the raw data.

7.  Produces a basic validation report comparing summary statistics and
    selected categorical distributions between the real and mock
    datasets.

8.  Saves `mock_data` as an internal package dataset using
    [`usethis::use_data()`](https://usethis.r-lib.org/reference/use_data.html).

## Usage

``` r
mock_data
```

## Format

An object of class `list` of length 2.

## Details

### Inputs (local / confidential)

- `FADN_raw_data.RData`: Must contain raw FADN microdata.

- `inst/scripts/dictionary_FADN.R`: Must create `dict_FADN` with (at
  least) the columns `var_common`, `type` (values `"categorical"` or
  `"continuous"`), and `needed_in_FADN2Footprint` (e.g., `"T"` for
  required variables).

### Outputs

- `mock_data`: A data.frame/tibble saved into the package data using
  `usethis::use_data(mock_data, overwrite = TRUE)`.

- `validation_report`: A list (created in-memory) with:

  - `summary_comparison`: mean and SD comparison for up to 10 continuous
    variables.

  - `categorical_comparison`: proportional tables for up to 5
    categorical variables.

## Confidentiality / disclosure control

This script is a *utility* to reduce disclosure risk, but it does
**not** guarantee anonymisation. In particular, users should review:

- the identifier drop list (`ID`, `PACAGE`, `SIRET`, `NUTS3`);

- rare-category threshold (\\\le 3\\ occurrences are collapsed to
  `"Other"`);

- winsorisation limits (1st and 99th percentiles);

- noise magnitude (10\\

- sampling layers and minimum stratum size (`n_farms/5 >= 3`).

## Dependencies

Requires dplyr, tidyr, and usethis.

## Side effects

- Loads a local `.RData` file.

- Sources `dictionary_FADN.R`.

- Writes/updates a package dataset via
  [`usethis::use_data()`](https://usethis.r-lib.org/reference/use_data.html).

## See also

[`use_data`](https://usethis.r-lib.org/reference/use_data.html)
