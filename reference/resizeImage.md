# resize an image using the 'nearest neighbors' or the 'bilinear' method

resize an image using the 'nearest neighbors' or the 'bilinear' method

## Usage

``` r
resizeImage(image, width, height, method = "nearest", normalize_pixels = FALSE)
```

## Arguments

- image:

  matrix or 3-dimensional array where the third dimension is equal to 3

- width:

  a number specifying the new width of the image. Corresponds to the
  image-rows.

- height:

  a number specifying the new height of the image. Corresponds to the
  image-columns.

- method:

  one of 'nearest', 'bilinear'

- normalize_pixels:

  a boolean. If TRUE, then the output pixel values will be divided by
  255.0 (see the details for the range of the output)

## Value

depending on the input, either a matrix or an array

## Details

This function down- or upsamples an image using the 'nearest neighbors'
or the 'bilinear' method

If the maximum value of the image is at most 1.0, then the pixel values
are multiplied by 255.0 before the image is resized. Therefore an image
with values between 0 and 1 is returned with values between 0 and 255,
and *normalize_pixels = TRUE* returns it with values between 0 and 1.
This is also the case for an image in the range 0 to 255 that has no
value above 1.0 (for instance a mask with the values 0 and 1). An image
with a maximum above 1.0 keeps its values, and *normalize_pixels = TRUE*
divides them by 255.0.

The 'bilinear' method interpolates between the centres of the pixels,
therefore the output values are always inside the range of the input
values (after the multiplication by 255.0, if there is one).

## Author

Lampros Mouselimis

## Examples

``` r

path = system.file("tmp_images", "2.jpg", package = "OpenImageR")

image = readImage(path)

resiz = resizeImage(image, width = 32, height = 32, method = 'nearest')
```
