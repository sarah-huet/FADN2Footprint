# Compare package estimates to literature reference values

Compare package estimates to literature reference values

## Usage

``` r
validate_against_literature(estimates, references)
```

## Arguments

- estimates:

  A data.frame with columns: indicator, product, estimate

- references:

  A data.frame with columns: indicator, unit, product, area,
  lit_midpoint, lit_min, lit_max, tolerance_pct, reference

## Value

A data.frame with comparison results and a pass/fail column
