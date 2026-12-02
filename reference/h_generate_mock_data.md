# Generate mock FADN data from descriptive statistics

Handles three cases:

1.  General stats (no grouping) -\> one block of n rows

2.  Stats grouped by one or more factors (e.g., farm_type, country) -\>
    generates rows per group proportionally or with explicit counts

## Usage

``` r
h_generate_mock_data(
  n = 500,
  continuous_stats = NULL,
  categorical_stats = NULL,
  group_cols = NULL,
  group_weights = NULL,
  seed = 42
)
```

## Arguments

- n:

  Total number of rows to generate.

- continuous_stats:

  Data.frame with columns: variable, mean, sd, min, max, optionally the
  quartiles p25, p50, p75 (used to reproduce the shape and the zero
  share of the distribution), optionally `p_nonzero` (share of non-zero
  values, 0-1, used for a zero-inflated gamma when the quartiles are
  missing), and optionally grouping columns (e.g., farm_type, country).

- categorical_stats:

  Data.frame with columns: variable, level, count, and optionally the
  same grouping columns.

- group_cols:

  Character vector of column names used for grouping (e.g.,
  c("farm_type", "country")). NULL = no grouping.

- group_weights:

  Named list or data.frame defining how to split n across groups. If
  NULL, rows are split equally across groups. As data.frame: must
  contain group_cols + a "weight" or "count" column.

- seed:

  Random seed.

## Value

A data.frame.
