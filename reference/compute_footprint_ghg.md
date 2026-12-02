# Compute greenhouse gas emissions (GHGE) footprints for crops and herd outputs

compute_footprint_ghg is a high-level wrapper that computes and caches
greenhouse gas emission (GHGE) footprints for cropping activities and
for herd outputs (milk, meat, eggs) from a prepared FADN2Footprint
object. The function calls lower-level modules that implement the
detailed GHGE calculations (currently f_GHGE_crops and
f_GHGE_herd_output) and stores results in the object@footprints\$GHGE
slot.

## Usage

``` r
compute_footprint_ghg(object, overwrite = FALSE, account_pseudoherd = TRUE)
```

## Arguments

- object:

  An S4 object of class "FADN2Footprint" prepared by the package
  workflow. The object must contain the slots and intermediate data
  required by the helper functions f_GHGE_crops and f_GHGE_herd_output
  (for example: object@farm, object@traceability\$id_cols,
  object@practices, object@herd, object@output, etc.).

- overwrite:

  Logical (default FALSE). If FALSE and cached results exist, the
  function returns the cached object and no recomputation is performed.
  If TRUE, existing cached GHGE results are ignored and computations are
  re-run.

- account_pseudoherd:

  Logical (default TRUE). If TRUE, the function also computes and stores
  pseudo‑herd GHGE impacts; if FALSE, pseudo‑herd calculations are
  skipped.

## Value

The input FADN2Footprint S4 object updated with GHGE footprints:

- object@footprints\$GHGE\$GHGE_crops: table with crop GHGE results (per
  traceable farm / activity as produced by f_GHGE_crops),

- object@footprints\$GHGE\$GHGE_milk: table with GHGE allocated to milk
  (as produced by f_GHGE_herd_output). The returned object can be
  further processed by downstream functions in the package or inspected
  to extract GHGE tables.

## Details

The function performs the following steps:

- validates that the supplied object inherits from the S4 class
  "FADN2Footprint";

- if cached GHGE results already exist in `object@footprints$GHGE` and
  `overwrite = FALSE`, the function returns the cached results (with a
  message) and no further computation is performed;

- otherwise the function:

  1.  calls f_GHGE_crops(object) to compute per‑farm / per‑activity crop
      greenhouse gas emissions and stores the returned table in
      `object@footprints$GHGE$GHGE_crops`;

  2.  calls f_GHGE_herd_output(object) to compute GHGE allocated to herd
      outputs (milk, meat, eggs) and stores the results in
      `object@footprints$GHGE$GHGE_milk`, `$GHGE_meat`, and
      `$GHGE_eggs`;

- finally the updated FADN2Footprint object (with added/updated
  footprints) is returned.

Note:

- The function delegates the domain-specific computations to
  f_GHGE_crops and f_GHGE_herd_output; those helper functions must be
  available and compatible with the structure of the provided
  FADN2Footprint object.

- The object returned is the original S4 object with updated footprints
  stored under object@footprints\$GHGE. Users can inspect those slots
  after the call to access per‑farm GHGE results.

## See also

f_GHGE_crops, f_GHGE_herd_output

## Examples

``` r
if (FALSE) { # \dontrun{
# f is a prepared FADN2Footprint object
# Compute and cache GHGE footprints (uses cached values if available)
f_updated <- compute_footprint_ghg(f)

# Force recomputation even if cached results are present
f_updated2 <- compute_footprint_ghg(f, overwrite = TRUE)

# Access the stored GHGE tables
f_updated@footprints$GHGE$GHGE_crops
f_updated@footprints$GHGE$GHGE_milk
} # }
```
