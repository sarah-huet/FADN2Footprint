# Reference Global Warming Potentials used for conversion to CO2 equivalents

`GWP` is an **internal** auxiliary vector distributed with the
**FADN2Footprint** package.

## Usage

``` r
GWP
```

## Format

A named vector.

## Source

Built from Table 8.A.1 in
https://www.ipcc.ch/site/assets/uploads/2018/02/WG1AR5_Chapter08_FINAL.pdf

## Details

This dataset is intended for internal package use.

## References

Myhre, G., et al. (2013). *Anthropogenic and natural radiative forcing*,
in: *Climate Change 2013: The Physical Science Basis. Contribution of
Working Group I to the Fifth Assessment Report of the Intergovernmental
Panel on Climate Change*. Cambridge University Press, Cambridge, United
Kingdom and New York, NY, USA.

## Examples

``` r
# Inspect vector
data(GWP)
GWP
#> CH4 N20 
#>  28 265 
```
