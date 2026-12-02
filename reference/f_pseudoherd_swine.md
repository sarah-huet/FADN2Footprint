# Estimate pseudo-herd for swine based on rearing stage balancing

f_pseudoherd_swine estimates a "pseudo-herd" of swine animals for the
meat production workshop by reconciling the number of animals observed
at each rearing stage (piglets, fattening pigs, breeding sows) with the
flows implied by rearing parameters (turnover rates and litter/offspring
size). This allows the number of animals recorded in one rearing stage
to be consistently propagated to the others, producing a balanced herd
at equilibrium.

## Usage

``` r
f_pseudoherd_swine(object, overwrite = FALSE)
```

## Arguments

- object:

  An S4 object of class "FADN2Footprint" prepared by the package
  workflow, providing 'object@traceability\$id_cols' and all data
  required by f_herd_rearing_param_swine.

- overwrite:

  Logical. If TRUE, recompute and replace cached results.

## Value

A list with two elements:

- rearing_param:

  A tibble with one row per farm containing the traceability id columns
  and rearing parameters (turnover rates, time to first stage, and
  offspring rate) used in the balancing process.

- pseudoherd:

  A tibble in long format with one row per farm × FADN_code_letter
  (LPIGLET, LPIGFAT, LPIGOTH, LSOWBRE), containing the column Qeq_meat:
  the balanced (pseudo-herd) number of animals for the meat production
  workshop.

## Details

The function proceeds in two main steps:

**1. Model farm rearing process:** f_herd_rearing_param_swine is called
to derive rearing parameters (turnover rates rt_LPIGLET, rt_LPIGOTH,
rt_LPIGFAT, rt_LSOWBRE, and offspring_LSOWBRE) and observed animal
counts (LPIGLET_Qobs, LPIGOTH_Qobs, LPIGFAT_Qobs, LSOWBRE_Qobs) for each
farm. Unlike cattle, swine has no mixed livestock categories to
disaggregate.

**2. Estimate pseudo-herd:**

- *2.1 Differentiate farm workshops*: all swine categories are treated
  as belonging to a single meat production workshop (no milk workshop,
  as for cattle).

- *2.2 Balance number of animals in each workshop*:

  - *Aggregation by rearing stage*: observed counts and turnover rates
    are aggregated into three rearing stages — juveniles (piglets),
    fattening (other + fattening pigs, weighted average turnover rate),
    and breeders (sows), together with the offspring rate per sow.

  - *Herd at equilibrium*: for each farm, the rearing stage with the
    largest implied herd size (Q_max) is identified by comparing
    observed counts to the counts that would be implied by the other
    stages via the turnover rates and offspring rate. The equilibrium
    quantities (Qeq_j, Qeq_f, Qeq_b) for juveniles, fattening and
    breeders are then derived consistently from the stage with the
    maximum implied herd size.

  - *Balanced number of animals*: the difference between equilibrium and
    observed quantities at each stage is distributed across the
    corresponding FADN livestock categories (LPIGLET, LPIGFAT, LPIGOTH,
    LSOWBRE), added back to the observed counts, and returned in long
    format with one row per farm × FADN_code_letter.

## See also

f_herd_rearing_param_swine, f_pseudoherd_cattle, f_pseudoherd_poultry,
f_pseudoherd_animals

## Examples

``` r
if (FALSE) { # \dontrun{
# f is a prepared FADN2Footprint object
pseudoherd_swine <- f_pseudoherd_swine(f)
head(pseudoherd_swine$pseudoherd)
head(pseudoherd_swine$rearing_param)
} # }
```
