# Keep (retain) only specific farms in a FADN2Footprint object

This function filters a FADN2Footprint object so that ONLY the specified
farms are retained across all data slots (farm, crop, herd, inputs,
practices, footprints, etc.). It automatically handles nested lists and
updates the traceability slot to log discarded farms (those NOT kept).

## Usage

``` r
m_keep_farms(object, farms_to_keep)

# S4 method for class 'FADN2Footprint'
m_keep_farms(object, farms_to_keep)
```

## Arguments

- object:

  A `FADN2Footprint` object.

- farms_to_keep:

  A `data.frame` or `tibble` containing at least the ID columns defined
  in `object@traceability$id_cols`. It may optionally contain a `reason`
  column describing why the farm is being kept.

## Value

The filtered `FADN2Footprint` object.

## Details

This function filters a FADN2Footprint object so that ONLY the specified
farms are retained across all data slots (farm, crop, herd, inputs,
practices, footprints, etc.). It automatically handles nested lists and
updates the traceability slot to log discarded farms (those NOT kept).

Additionally, this function updates the traceability slot to log
discarded farms.

## Examples

``` r
if (FALSE) { # \dontrun{
# Define farms to keep (e.g., a study subset)
subset <- data.frame(ID = c(101, 105), YEAR = c(2020, 2020), reason = "Study cohort")

# Keep only them
obj_subset <- m_keep_farms(my_obj, subset)
} # }
```
