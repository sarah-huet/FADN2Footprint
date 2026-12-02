# Accessors for FADN2Footprint Objects

Methods to access internal data slots (farm, crop, herd, input, output)
from a
[`FADN2Footprint`](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-class.md)
object.

## Usage

``` r
farm_data(x)

# S4 method for class 'FADN2Footprint'
farm_data(x)

crop_data(x)

# S4 method for class 'FADN2Footprint'
crop_data(x)

herd_data(x)

# S4 method for class 'FADN2Footprint'
herd_data(x)

input_data(x)

# S4 method for class 'FADN2Footprint'
input_data(x)

output_data(x)

# S4 method for class 'FADN2Footprint'
output_data(x)
```

## Arguments

- x:

  An object of class
  [`FADN2Footprint`](https://sarah-huet.github.io/FADN2Footprint/reference/FADN2Footprint-class.md).

## Value

- `farm_data`: A data frame containing farm structural characteristics.

- `crop_data`: A data frame containing cropping data.

- `herd_data`: A data frame containing herd and livestock data.

- `input_data`: A data frame containing input costs and quantities.

- `output_data`: A named list containing data frames for crops, meat,
  milk, and live animals.

## Examples

``` r
if (FALSE) { # \dontrun{
# Assuming 'my_fadn_obj' is an object created by data_4FADN2Footprint()

# Access farm characteristics
df_farm <- farm_data(my_fadn_obj)

# Access crop data
df_crop <- crop_data(my_fadn_obj)

# Access output data (returns a list)
list_out <- output_data(my_fadn_obj)
} # }
```
