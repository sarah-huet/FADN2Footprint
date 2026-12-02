# Remove farms from a FADN2Footprint object

This function filters out specific farms from all data slots (farm,
crop, herd, inputs, practices, footprints, etc.) of a FADN2Footprint
object. It automatically handles nested lists and updates the
traceability slot to log discarded farms.

## Usage

``` r
m_remove_farms(object, farms_to_remove)

# S4 method for class 'FADN2Footprint'
m_remove_farms(object, farms_to_remove)
```

## Arguments

- object:

  A `FADN2Footprint` object.

- farms_to_remove:

  A `data.frame` or `tibble` containing at least the ID columns defined
  in `object@traceability$id_cols`. It may optionally contain a
  `problem` column describing why the farm is being removed.

## Value

The pruned `FADN2Footprint` object.

## Details

This function filters out specific farms from all data slots (farm,
crop, herd, inputs, practices, footprints, etc.) of a FADN2Footprint
object. It automatically handles nested lists and updates the
traceability slot to log discarded farms.

Additionally, this function updates the traceability slot to log
discarded farms.

## Examples

``` r
if (FALSE) { # \dontrun{
# Define farms to remove (e.g., outliers)
outliers <- data.frame(ID = c(101, 105), YEAR = c(2020, 2020), problem = "Outlier in GHGE")

# Remove them
obj_clean <- m_remove_farms(my_obj, outliers)
} # }
```
