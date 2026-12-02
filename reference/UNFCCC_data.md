# UNFCCC CRT 2026 Reference Data for Agriculture and Energy

A dataset containing selected country- and inventory-year-specific data
extracted from the UNFCCC Common Reporting Tables (CRT) 2026 submission
files. These data provide activity data and implied emission factors
used in the agricultural footprint calculations.

## Usage

``` r
data(UNFCCC_data)
```

## Format

A named list containing 7 data frames (tibbles):

- table3As2:

  **Table 3.A (Sheet 2 of 2): Enteric Fermentation.** Contains live
  weights (kg per head) by livestock category, country, and inventory
  year.

- table3Bas1:

  **Table 3.B(a) (Sheet 1 of 2): CH4 Emissions from Manure Management.**
  Contains livestock population, typical animal mass, volatile-solids
  excretion, and methane-producing capacity by country, year, and
  category.

- table3Bas2:

  **Table 3.B(a) (Sheet 2 of 2): CH4 Emissions from Manure Management.**
  Contains animal-waste-management-system allocations and methane
  conversion factors by country, year, livestock category, climate
  region, and manure management system.

- table3Bb:

  **Table 3.B(b): N2O Emissions from Manure Management.** Contains
  directly reported N2O implied emission factors by country, year, and
  manure management system. Factors are in kg N2O-N per kg N handled;
  missing reported values fall back to UNFCCC averages, then to IPCC
  defaults at runtime.

- table3D:

  **Table 3.D: Agricultural Soils.** Contains the long-form reported
  Table 3.D data, including activity, emissions, and implied emission
  factors.

- EF_managed_soils:

  **Derived Emission Factors for Soils.** Reported implied emission
  factors from Table 3.D, keyed by country and inventory year. The
  factors retain the units reported for each soil process.

- EF_fuel:

  **Table 1.A(a) (Sheet 4 of 4): Fuel combustion activities.** Contains
  implied emission factors for liquid-fuel combustion in the
  agriculture/forestry/fishing sector, keyed by country and inventory
  year: CO2 in t CO2/TJ, CH4 in kg CH4/TJ, and N2O in kg N2O/TJ.

## Source

United Nations Framework Convention on Climate Change (UNFCCC), 2026
Common Reporting Tables. See
<https://unfccc.int/process-and-meetings/transparency-and-reporting/greenhouse-gas-data>

## Details

Country and year are retained as keys; individual table coverage varies
by Party and reporting year. The Danish legacy annex duplicate is
excluded in the data build so that each CRT cell contributes only once.

Livestock tables (`table3As2`, `table3Bas1`, `table3Bas2`) keep the
cleaned CRT label (`Animal_cat`) and its `species`, and are expanded to
one row per matched FADN category (`FADN_code_letter`). `fadn_match`
names the matching rule and `match_level` its specificity (1 = closest
FADN category, e.g. dairy cattle to LCOWDAIR or sows to LSOWBRE; 2 =
group of FADN categories, e.g. non-dairy cattle to all cattle except
LCOWDAIR; 3 = whole species). Only the most specific level is kept for
each FADN category, country and year, and aggregate CRT rows are dropped
when sub-categories are reported, so populations are not double counted.
CRT categories without an FADN equivalent (e.g. deer, fur-bearing
animals) keep `NA` FADN_code_letter. At runtime, missing country-year
values are replaced by the mean of the same category for the same
country across years, then by the mean of the category across all
countries and years.
