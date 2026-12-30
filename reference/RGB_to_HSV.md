# Conversion of RGB to HSV colour type

Conversion of RGB to HSV colour type

## Usage

``` r
RGB_to_HSV(input_data)
```

## Arguments

- input_data:

  a 3-dimensional array (RGB image) where the third dimension is equal
  to 3

## Value

a 3-dimensional array with the hue, the saturation and the value in the
first, second and third slice

## Details

Meaning: RGB (Red-Green-Blue) to HSV (Hue, Saturation, Value) colour
conversion

The formulas are those of the HSI colour model, therefore the result
differs from the
[`grDevices::rgb2hsv`](https://rdrr.io/r/grDevices/rgb2hsv.html)
function:

- the hue is an angle in radians between 0 and 2 \* pi. Gray and black
  pixels have no hue, for them the function returns pi / 2

- the saturation is 1 - 3 \* min(R, G, B) / (R + G + B), and 0 for black
  pixels

- the value is the mean of R, G and B, in the units of the input

## Examples

``` r

library(OpenImageR)

set.seed(1)
array_3d = array(sample(1:255, 675, replace = TRUE), c(15, 15, 3))

res = RGB_to_HSV(array_3d)
```
