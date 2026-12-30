# Conversion of RGB to Lab colour type

Conversion of RGB to Lab colour type

## Usage

``` r
RGB_to_Lab(input_data)
```

## Arguments

- input_data:

  a 3-dimensional array (RGB image) where the third dimension is equal
  to 3. The pixel values should be in the range 0 to 255 or in the range
  0 to 1

## Details

Meaning: RGB (Red-Green-Blue) to LAB (Lightness, A-colour-dimension,
B-colour-dimension) colour conversion

If the maximum of the image is at most 1, then the range of the pixel
values is taken as 0 to 1, otherwise as 0 to 255. The lightness is
between 0 (black) and 100 (white). A pixel with a missing value is
missing in all 3 output channels.

## References

https://www.epfl.ch/labs/ivrl/research/snic-superpixels/

## Examples

``` r

library(OpenImageR)

set.seed(1)
array_3d = array(sample(1:255, 675, replace = TRUE), c(15, 15, 3))

res = RGB_to_Lab(array_3d)
```
