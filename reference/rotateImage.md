# Rotate an image using the 'nearest' or 'bilinear' method

Rotate an image by angle using the 'nearest' or 'bilinear' method

## Usage

``` r
rotateImage(image, angle, method = "nearest", mode = "same", threads = 1)
```

## Arguments

- image:

  matrix, data frame or 3-dimensional array where the third dimension is
  equal to 3

- angle:

  specifies the number of degrees (between 0 and 360). The image is
  rotated counter-clockwise

- method:

  a string specifying the interpolation method when rotating an image (
  'nearest', 'bilinear' )

- mode:

  one of 'full', 'same' (same indicates that the ouput image will have
  the same dimensions with initial image, full that the output image is
  as big as necessary to include the whole rotated image)

- threads:

  the number of cores to run in parallel

## Value

depending on the input, either a matrix or an array

## Details

This function rotates an image counter-clockwise around its centre by a
user-specified angle. The output pixels outside of the rotated image are
0.

The
[`rotateFixed`](https://mlampros.github.io/OpenImageR/reference/rotateFixed.md)
function rotates in the opposite direction (clockwise): for an angle of
90, 180 or 270 degrees *rotateImage(image, angle, mode = 'full')* is
equal to *rotateFixed(image, 360 - angle)*.

## Examples

``` r

path = system.file("tmp_images", "2.jpg", package = "OpenImageR")

image = readImage(path)

r = rotateImage(image, 75, threads = 1)
```
