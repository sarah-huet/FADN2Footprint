# Prune farms from a FADN2Footprint object based on filtering conditions

This function filters farms in a FADN2Footprint object based on
specified conditions, and cascades these filters through all related
data slots to maintain consistency.

## Usage

``` r
m_prune_farms(object, ...)

# S4 method for class 'FADN2Footprint'
m_prune_farms(object, ...)
```

## Arguments

- object:

  A FADN2Footprint object containing farm data and related information.

- ...:

  Additional filtering conditions to apply to the farm data. These
  should be valid expressions that can be used with dplyr::filter(). For
  example: `COUNTRY == "FRA"`, `ORGANIC == TRUE`, etc.

## Value

A FADN2Footprint object with:

- The farm data filtered according to the specified conditions

- All related data slots (crop, herd, input, etc.) filtered to only
  include data corresponding to the remaining farms

## Details

The function performs a cascading filter operation:

1.  First filters the main farm data based on the provided conditions

2.  Then filters all other data slots to only include data for the
    remaining farms

3.  Handles both simple data.frame slots and nested list structures

Additionally, this function updates the traceability slot to log
discarded farms.

## See also

[`FADN2Footprint`](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-package.md)
for the class definition

## Examples

``` r
if (FALSE) { # \dontrun{
# Filter to keep only farms from France
pruned_obj <- m_prune_farms(fadn_obj, COUNTRY == "FRA")

# Filter to keep only large farms in France
pruned_obj <- m_prune_farms(fadn_obj,
                         COUNTRY == "FRA", ORGANIC == TRUE)
} # }
```
