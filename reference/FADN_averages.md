# FADN-derived Regional Averages for Livestock Parameters

A named list of internal reference datasets aggregated from farm-level
FADN data. Each element contains regional averages at the NUTS2 level,
with country-level and EU-level fallbacks applied to handle missing
observations. This dataset is used internally by the `FADN2Footprint`
package to supply default parameter values when farm-level data are
insufficient.

## Usage

``` r
FADN_averages
```

## Format

A named list with the following elements:

- sales_shares:

  A data frame with one row per NUTS2 region containing the average
  share of slaughter sales (`_share_SSN`) and rearing sales
  (`_share_SRN`) over total livestock sales (`SN`), for each livestock
  category. See Details for the imputation hierarchy. Variables include:

  NUTS2

  :   NUTS2 regional code (character).

  COUNTRY

  :   Country code (character).

  `[PREFIX]`\_share_SSN

  :   Weighted average share of slaughter sales, bounded in \\\`\[0,
      1\]\`\\.

  `[PREFIX]`\_share_SRN

  :   Weighted average share of rearing sales, bounded in \\\`\[0,
      1\]\`\\.

- nuts2_GE:

  A data frame with one row per NUTS2 region x livestock category
  containing the mean and standard deviation of daily gross energy
  intake per animal, derived from
  [`f_herd_feed()`](https://sarah-huet.github.io/FADN2Footprint/reference/f_herd_feed.md).
  Variables include:

  FADN_code_letter

  :   Livestock category code as used in FADN (character).

  NUTS2

  :   NUTS2 regional code (character).

  COUNTRY

  :   Country code (character).

  mean_GE_MJ_anim

  :   Mean daily gross energy intake per animal (MJ animal\\^{-1}\\
      day\\^{-1}\\).

  sd_GE_MJ_anim

  :   Standard deviation of daily gross energy intake per animal (MJ
      animal\\^{-1}\\ day\\^{-1}\\).

## Details

Both datasets follow the same three-step geographic imputation hierarchy
to handle missing values:

1.  Weighted mean at **NUTS2** level (primary).

2.  Weighted mean at **country** level if the NUTS2 value is `NA`.

3.  Unweighted mean at **EU** level if both NUTS2 and country values are
    `NA`.

**sales_shares** — Shares are computed at farm level as:
\$\$\text{share\\SSN} = \frac{\text{SSN}}{\text{SN}}, \quad
\text{share\\SRN} = \frac{\text{SRN}}{\text{SN}}\$\$ and set to `NA`
when `SN = 0`. Aggregation uses FADN farm weights (`WF`).

**nuts2_GE** — Gross energy intake is derived from
[`f_herd_feed`](https://sarah-huet.github.io/FADN2Footprint/reference/f_herd_feed.md)
and expressed as a daily value by dividing the annual estimate by 365:
\$\$GE\_{\text{day}} = \frac{GE\_{\text{year}}}{365}\$\$

## Note

This is an internal package dataset produced during the `FADN2Footprint`
data preparation pipeline. It is not intended for direct use by end
users but can be accessed via `FADN2Footprint:::FADN_averages`.

## See also

[`h_average_practices`](https://sarah-huet.github.io/FADN2Footprint/reference/h_average_practices.md),
[`f_herd_feed`](https://sarah-huet.github.io/FADN2Footprint/reference/f_herd_feed.md)

## Examples

``` r
if (FALSE) { # \dontrun{
# Access the full list
FADN2Footprint:::FADN_averages

# Access livestock sales shares by NUTS2
FADN2Footprint:::FADN_averages$sales_shares

# Access gross energy averages by NUTS2 and livestock category
FADN2Footprint:::FADN_averages$nuts2_GE
} # }
```
