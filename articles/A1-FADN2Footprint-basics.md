# FADN2Footprint basics: the FADN2Footprint class and object construction

Sarah HUET, Kassoum AYOUBA & Valentin BELLASSEN

<sarah.huet@inrae.fr> <valentin.bellassen@inrae.fr>

[FADN2Footprint Home Page](https://sarah-huet.github.io/FADN2Footprint/)

If you use FADN2Footprint, please acknowledge and cite FADN2Footprint in
your publications:

**FADN2Footprint: an R package to infer agricultural practices and
compute farms environmental footprints from FADN data**. Huet, Ayouba &
Bellassen (in prep.)

![](logo.jpg)

This package depends on R (\>= 4.1.0).

|                                                                    |
|:-------------------------------------------------------------------|
| /!\CAUTION /!\\                                                    |
| This package have been tested for cereals and milk productions.    |
| Estimates for other productions are not reliable yet.              |
| Make sure you filter farms in field crops and dairy farming types. |

## Overview

The FADN2Footprint package provides a standardized framework for
transforming raw FADN microdata (EU FADN or national FADN extracts) into
a standardized internal representation that can be used to compute:

- Farm practice indicators (e.g., fertilizer quantity/quality, pesticide
  use, tillage intensity, crop diversity, yields, hedge density, ground
  cover, livestock density, feed intake, manure systems, etc.)

- Environmental footprint: greenhouse gas emissions, biodiversity
  impacts (upcoming: water consumption/pollution)

- Economic performance (price premium, value-added per annual working
  unit, operating margin per non-salaried AWU, return on assets)

- Social performance (employment, generational renewal, farmer
  education)

The package follows a life cycle assessment (LCA) spirit with Scope 3
boundaries.

## The FADN2Footprint S4 class

At the heart of the package is the `FADN2Footprint` S4 class object,
created with the constructor function
[`data_4FADN2Footprint()`](https://sarah-huet.github.io/FADN2Footprint/reference/data_4FADN2Footprint.md).
It stores your input data, intermediate calculations, and final results
in a structured, traceable manner.

A `FADN2Footprint` object is an S4 container that stores:

- Parsed “internal tables” derived from your raw farm-year dataset
  (still linked by identifiers): farm, crop, herd, input, and output
  tables,

- Optional landscape metrics (hedges, mean field size, ground cover,
  etc.),

- “Empty-by-default” slots for agricultural practice indicators and
  footprint results (to be filled by later modules),

- A traceability log that records key transformations applied during
  construction (e.g., identifier variable names, column removal,
  variable mapping decisions, detected naming scheme).

The constructor returns an S4 instance with (at least) the following
slots:

| Slot | Description | Status After Construction |
|----|----|----|
| `farm` | Farm characteristics (size, location, type) | Parsed from input data |
| `crop` | Crop data (area, production, yield, sales, etc.) | Parsed from input data |
| `herd` | Livestock herd data (Number of head, purchase, sales, etc.) | Parsed from input data |
| `input` | Input use (fertilizers, pesticides, energy, etc.) | Parsed from input data |
| `output` | Production outputs and yields | Parsed from input data |
| `landscape_metrics` | User-provided landscape data | As provided (or `NULL`) |
| `practices` | Practice indicators | Inferred |
| `footprints` | Environmental/economic footprints | Inferred |
| `traceability` | Data processing logs | Populated with mapping details |

In the crop, herd and output tables, the variable FADN_code_letter
encode crops, animals and products using the EU FADN codes.

``` r


data_extra$crops |> 
    dplyr::select(FADN_code_letter, FADN_code_description) |>
    gt()
```

``` r


data_extra$livestock |> 
    dplyr::select(FADN_code_letter, FADN_code_description) |>
    gt()
```

``` r


data_extra$output |> 
    dplyr::select(FADN_code_letter, FADN_code_description) |>
    gt()
```

## Building a FADN2Footprint Object

Constructing a valid `FADN2Footprint` object requires three main steps:

1.  Load your raw data and, the package variable dictionary using
    `data('var_dict')`

2.  Call the constructor function
    [`data_4FADN2Footprint()`](https://sarah-huet.github.io/FADN2Footprint/reference/data_4FADN2Footprint.md)

3.  Inspect and validate the resulting object

### What you need to build an object

To build a `FADN2Footprint` object you need:

- A raw European FADN data.frame at farm-year level (wide format). NB:
  If you are using a national FADN, please, refer to the vignette “Data
  Preparation for National FADN and LPIS”

- A set of identifier columns (id_cols) that must include at least:
  “ID”, “YEAR”, “COUNTRY”

- A variable dictionary (var_dict) that maps your dataset column names
  (EU/national extract) to the package’s internal “common” names
  (var_common)

- Optionally: A landscape_metrics data.frame (e.g., hedge density, mean
  field size, ground cover), which is stored and can be used later to
  compute landscape-related indicators and footprints.

``` r

# The packaged mock data contains one synthetic observation per farm-year.
data("mock_data", package = "FADN2Footprint")
fadn_fict <- mock_data$fadn_fict
data("dict_FADN", package = "FADN2Footprint")
```

``` r


head(fadn_fict) |> gt()
```

### Build from a FADN dataset already matching the internal dictionary

``` r



my_object <- FADN2Footprint::data_4FADN2Footprint(
  df       = fadn_fict,
  var_dict = dict_FADN,
  id_cols  = c("ID", "YEAR", "COUNTRY")
)
```

------------------------------------------------------------------------

## Inferring practices

Before computing footprints we first need to infer practices.

``` r


my_object_w_practices = FADN2Footprint::infer_practices(my_object)
```

## Compute footprints

Once we inferred practices, we can compute environmental footprints.

``` r


my_object_GHGE = FADN2Footprint::compute_footprint_ghg(my_object_w_practices)
```

``` r


data("data_extra", package = "FADN2Footprint")
# These are default parameter values for the BVIAS model.
# These parameters have been calibrated on in situ measurement from the literature.
# See Huet, S., Diallo, A., Regolo, J., Ihasusta, A., Arnaud, L., Bellassen, V., 2026. Biodiversity impact of agricultural products in France: Greater differences across product types than food quality schemes. Ecological Economics 248, 109072. https://doi.org/10.1016/j.ecolecon.2026.109072


my_object_biodiv = FADN2Footprint::compute_footprint_biodiv(
  my_object_w_practices,
  BVIAS_constants = data_extra$BVIAS_var_constant,
  BVIAS_weights = data_extra$BVIAS_var_weight)
```

## Object overview

After running
[`infer_practices()`](https://sarah-huet.github.io/FADN2Footprint/reference/infer_practices.md)
and the footprint functions, a `FADN2Footprint` object contains the
following nine S4 slots. The exact set of populated nested elements
depends on the input data and which footprint functions were run.

[TABLE]
