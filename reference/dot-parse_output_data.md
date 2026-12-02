# Parse and Structure Farm Output Data from Harmonised FADN Input

An internal function that extracts, structures, and enriches farm output
variables across four output categories from harmonised FADN data:

1.  **Crop outputs**: production quantities, sales, and yields per crop
    × farm × year.

2.  **Animal products** (milk, eggs, wool): quantities and yields linked
    to their producing herd categories.

3.  **Meat outputs**: live-weight production and sales estimates for
    animals sold for slaughter.

4.  **Living animal outputs**: rearing sales (animals sold for
    reproduction or further fattening).

## Usage

``` r
.parse_output_data(df_harmonized, crop_data, herd_data, id_cols)
```

## Arguments

- df_harmonized:

  A [`tibble`](https://tibble.tidyverse.org/reference/tibble.html) or
  [`data.frame`](https://rdrr.io/r/base/data.frame.html) containing
  harmonised FADN variables in wide format. Must include `id_cols`
  columns and any animal product output variables matching recognised
  FADN output codes.

- crop_data:

  A [`tibble`](https://tibble.tidyverse.org/reference/tibble.html) as
  returned by
  [`.parse_crop_data`](https://sarah-huet.github.io/FADN2Footprint/reference/dot-parse_crop_data.md),
  containing one row per farm × year × crop with at minimum
  `FADN_code_letter`, `species`, `prod_t`, `sales_t`, `yield`, `SV`, and
  `TO`.

- herd_data:

  A [`tibble`](https://tibble.tidyverse.org/reference/tibble.html) as
  returned by
  [`.parse_herd_data`](https://sarah-huet.github.io/FADN2Footprint/reference/dot-parse_herd_data.md),
  containing one row per farm × year × livestock category with at
  minimum `FADN_code_letter`, `species`, `Qobs`, `SSN`, `SSV`, `SRN`,
  `SRV`, `SV`, and `TO`.

- id_cols:

  A `character` vector of column names used as farm × year identifiers
  (e.g., `c("FADN_ID", "YEAR")`).

## Value

A named `list` of four
[`tibble`](https://tibble.tidyverse.org/reference/tibble.html)s:

- `crop`:

  One row per farm × year × crop. Columns: `id_cols`,
  `FADN_code_letter`, `output`, `species`, `prod_t` (t), `sales_t` (t),
  `sales_e` (EUR), `output_e` (EUR), `yield` (t ha\\^{-1}\\).

- `other_herd_products`:

  One row per farm × year × output product × producing livestock
  category. Columns: `id_cols`, `FADN_code_letter_output`, `output`,
  `species`, `prod_t` (t), `sales_t` (t), `sales_e` (EUR), `output_e`
  (EUR), `FADN_code_letter` (producing livestock category), `Qobs`
  (head), `yield` (t head\\^{-1}\\).

- `meat`:

  One row per farm × year × livestock category. Columns: `id_cols`,
  `FADN_code_letter`, `output`, `species`, `sales_nb` (head), `prod_t`
  (t), `sales_t` (t), `sales_e` (EUR), `output_e` (EUR),
  `yield_t_sales_nb` (t head\\^{-1}\\), `prop_sales_Qobs`,
  `yield_t_Qobs` (t head\\^{-1}\\), `yield_e_Qobs` (EUR head\\^{-1}\\).

- `living_animals`:

  One row per farm × year × livestock category. Columns: `id_cols`,
  `FADN_code_letter`, `output`, `species`, `prod_nb` (head), `sales_nb`
  (head), `sales_e` (EUR), `output_e` (EUR).

## Details

### Step 1 — Metadata Setup

Valid animal product output codes are extracted from
`data_extra$output`, filtering out entries with missing `output` labels.
A regex pattern is built from these codes (sorted by decreasing length)
for column matching.

### Step 2 — Crop Outputs

Sourced directly from the pre-parsed `crop_data` object. Standard FADN
crop variables are mapped as:

- `SV` → `sales_e`: crop sales value (EUR).

- `TO` → `output_e`: total crop output value (EUR).

- `prod_t`, `sales_t`, `yield`: carried over from `crop_data`.

Rows with zero production and zero sales value are excluded.

### Step 3 — Other Animal Products (Milk, Eggs, Wool)

Animal product variables are extracted from `df_harmonized` by matching
recognised output codes, pivoted to long format, split into
`FADN_code_letter` and `variable` suffix via
[`extract`](https://tidyr.tidyverse.org/reference/extract.html), and
pivoted back to wide format. Standard FADN suffixes are renamed:

- `PRQ` → `prod_t`: production quantity (t).

- `SQ` → `sales_t`: sales quantity (t).

- `SV` → `sales_e`: sales value (EUR).

- `TO` → `output_e`: total output value (EUR).

Output metadata (`output`, `species`) are joined from
`data_extra$output`. Producer animals are linked via a one-to-many
mapping table (`from_livestock_category` in `data_extra$output`,
semicolon-delimited), joined against `herd_data` to retrieve observed
animal numbers (`Qobs`). Yield is computed as `prod_t / Qobs`.

### Step 4 — Meat Outputs

Sourced from `herd_data`. Animals sold for slaughter (`SSN`) are
assigned a live-weight production quantity using default live weights
from `data_extra$livestock`: \$\$\text{prod\\t} = \text{SSN} \times
\frac{\text{live\\weight\\kg}}{1000}\$\$ Output values (`output_e`) are
pro-rated from total output (`TO`) proportionally to slaughter sales
value (`SSV`) over total sales value (`SV`). Meat output type is
categorised by species and livestock code:

- `LBOV1` → `meat_veal`

- `LCOWDAIR` → `meat_cull_cow`

- cattle → `meat_beef`; swine → `meat_pork`; poultry → `meat_chicken`;
  others → `meat`.

Multiple yield metrics are computed (per animal sold, per observed
animal).

### Step 5 — Living Animal Outputs (Rearing Sales)

Animals sold for reproduction or further fattening (`SRN`, `SRV`) are
extracted from `herd_data`. Output values are pro-rated from `TO`
proportionally to rearing sales value over total sales value.

## See also

[`.parse_crop_data`](https://sarah-huet.github.io/FADN2Footprint/reference/dot-parse_crop_data.md),
[`.parse_herd_data`](https://sarah-huet.github.io/FADN2Footprint/reference/dot-parse_herd_data.md),
[`.parse_farm_data`](https://sarah-huet.github.io/FADN2Footprint/reference/dot-parse_farm_data.md),
[`data_4FADN2Footprint`](https://sarah-huet.github.io/FADN2Footprint/reference/data_4FADN2Footprint.md),
[`data_extra`](https://sarah-huet.github.io/FADN2Footprint/reference/data_extra.md)
