# Changelog

## OpenImageR 1.3.1

- I fixed the *‘superpixels()’* function: it no longer ends the R
  session for small or narrow images or for a very small or very big
  number of superpixels, the *“slico”* method works for every number of
  superpixels from 1 on, a number of superpixels bigger than the number
  of pixels (also *Inf*) is reduced to the number of pixels, and the
  *“slic”* method no longer loses memory in each call. **Results can
  change**: *‘lab_data’* of a 2-dimensional image is now the lightness
  (it was the b-channel, which is about 0), and it can be returned
  without *‘return_slic_data’*. Pixel values that are missing, infinite
  or outside of 0 to 255 (they gave wrong colours) and an output file
  that can not be written now give an error.
- I fixed the *“nearest”* method of the *‘resizeImage()’* function,
  which is also used by the *‘Augmentation()’* and the hash functions:
  the last row and column of the image are no longer replaced by the
  ones before them, images with a single row or column work, and there
  are no more warnings about the *‘width’* or *‘height’*. **Results can
  change**: each output pixel is now the input pixel at its centre,
  therefore resized images and hashes that use *resize = “nearest”* can
  differ from the previous versions.
- I fixed the *‘hash_apply()’* function: it no longer ends the R session
  with more than one thread, with missing values or with a *‘hash_size’*
  below 1, and *mode = “hash”* now uses the threads. The *‘hash_size’*
  is compared with the size of the images (it was compared with their
  number), and *‘rows’* times *‘columns’* has to be equal to the number
  of columns of the input matrix.
- The hash strings of *‘average_hash()’*, *‘dhash()’*, *‘phash()’* and
  *‘hash_apply()’* now include all bits. **Results can change**: the
  strings are longer if the square of *‘hash_size’* is not a multiple of
  8 (a *‘hash_size’* of 4 or 8 gives strings of the same length as
  before).
- I fixed the *‘HOG()’* and *‘HOG_apply()’* functions for missing values
  (they gave an error or ended the R session): a missing pixel now gives
  a missing value in the first orientation of the cells next to it, all
  other cells keep their values.
- The *‘HOG_apply()’* and *‘hash_apply()’* functions now read folders
  with gray, RGB and RGBA images, also if the types differ or the file
  extensions are in upper case, and they name the files that are not
  images or that have a different size.
- The *‘average_hash()’*, *‘phash()’* and *‘dhash()’* functions now
  accept a data frame, as documented, and give a clear error for an
  invalid *‘MODE’*.
- The *‘phash’* method is faster, because the cosines are computed only
  once per image. The hashes do not change.
- I fixed the *‘warpAffine()’* function: an enlarged or rotated image no
  longer has holes (pixels with a value of 0), the result no longer
  depends on the number of threads, and a transformation matrix of a
  wrong size no longer ends the R session. **Results can change**: each
  output pixel is now the nearest input pixel (before, the input pixels
  were moved to the output and their positions were cut to integers). A
  transformation matrix that is not a 2 x 3 matrix with finite values or
  that has no inverse, and values of *‘R’*, *‘C’* or *‘threads’* below 1
  now give an error.
- I fixed the *‘gabor_feature_engine()’* function of the
  *‘GaborFeatureExtract’* class. It no longer ends the R session if
  *‘img_nrow’* times *‘img_ncol’* is not equal to the number of columns
  of the input data (this is now an error), it accepts a data frame, and
  it is faster, especially for big filters. **Results can change**:
  *‘energy_aptitude’* now has the local energy in the first half of the
  columns and the amplitude in the second half, as in
  *‘gabor_feature_extraction()’* (before, the first half was the
  amplitude and the second half was 0).
- With *downsample_gabor = TRUE* the *‘magnitude’* of
  *‘gabor_feature_extraction()’* and *‘gabor_feature_engine()’* is now
  downsampled by rows and columns. **Results can change**: before, it
  had the values of the first columns of the image. The
  *‘gabor_feature_engine()’* now returns only the downsampled columns
  (the others were always 0), the matrices for *vectorize_magnitude =
  FALSE* have the downsampled size, and downsampling factors below 1
  give an error.
- The vignette about the Gabor features now explains that its output and
  accuracies come from a previous version, where *‘energy_aptitude’* did
  not include the local energy.
- For packages that use the C++ headers of this package: the
  *‘inner_func_gabor()’* method of the *‘Gabor_Features’* class now
  returns the local energy and the amplitude (before, only the
  amplitude), and it also accepts an object with the filters, so that
  they are computed only once for many images. The
  *‘gaborFeatures_matrix()’* method of the same class now needs such an
  object. The methods *‘seq_rcpp_range()’* and *‘inner_dilate_erode()’*
  of the *‘Utility_functions’* class, and *‘func_dct()’* and
  *‘dct_2d()’* of the *‘Image_Hashing’* class no longer exist.
- I fixed the *‘rotateImage()’* function, which is also used by the
  *‘Augmentation()’* and *‘invariant_hash()’* functions: the image is no
  longer shifted and no longer loses rows and columns, 0 and 360 degrees
  return the image itself, multiples of 90 degrees only move the pixels,
  the *“bilinear”* method uses the correct four pixels and weights, and
  *mode = “full”* includes the whole image also if it is not square.
  **Results can change**: the pixel values for all angles, and the size
  of the output for *mode = “full”*, which now depends on the angle.
- The documentation of *‘rotateImage()’* and *‘rotateFixed()’* now
  includes the direction: *‘rotateImage()’* rotates counter-clockwise
  and *‘rotateFixed()’* clockwise (as before).
- I fixed the arguments for the crop, the rotation and the threshold of
  the *‘Augmentation()’* function. **Results can change**:
  *‘crop_width’* and *‘crop_height’* keep the given rows and columns
  (before, the crop was shifted by one pixel, and a crop up to the last
  row or column gave an error), the rotation uses the *‘rotate_method’*
  (before, it used the *‘resiz_method’*), and *‘image_thresh’* gives 1
  for the pixels above the threshold and 0 for the others, as in
  *‘image_thresholding()’* (before, it was the opposite, and missing
  pixels became 1). A crop outside of the image now gives a clear error.
- The *‘ZCAwhiten()’* and *‘Augmentation()’* functions now accept as
  many components as the image has rows (before, *‘ZCAwhiten()’*
  compared *‘k’* with the number of columns and *‘Augmentation()’*
  allowed one component less).
- I fixed the *“bilinear”* method of the *‘resizeImage()’* function,
  which is also used by the *‘Augmentation()’* and the hash functions:
  the output values are always inside the range of the image (an
  enlarged image could have negative or too big values), the image is no
  longer shifted, images with a single row or column work, and an
  infinite pixel, or a missing pixel in *‘Augmentation()’*, no longer
  changes pixels that do not use it (*‘resizeImage()’* still gives an
  error for an image with missing pixels, as before). It also needs much
  less time and memory. **Results can change**: the positions are now
  based on the centres of the pixels, therefore resized images and
  hashes that use *resize = “bilinear”* can differ from the previous
  versions (a resize to the same size returns the image, as before).
- The documentation of *‘resizeImage()’* now explains that an image with
  a maximum of at most 1.0 is multiplied by 255 (as before), and what
  *‘normalize_pixels’* returns in this case.
- The *‘padding()’* function is faster for big images. The results do
  not change.
- I fixed the *‘dilationErosion()’* function: the window is now centred
  on the pixel (before, the pixel was its upper left corner, therefore
  objects moved up and left by half of the window). It is also faster,
  especially for big windows. **Results can change** for all windows
  bigger than 1 x 1.
- The *“LoG”* method of the *‘edge_detection()’* function now uses the
  *‘range_gauss’* parameter. **Results can change** if *‘range_gauss’*
  is not 2 (before, it was ignored). A gaussian filter whose weights are
  all equal, such as with a *‘gaussian_dims’* of 1 or 2, now gives a
  clear error.
- The *‘NormalizeObject()’*, *‘norm_matrix_range()’*,
  *‘edge_detection()’* and *‘imageShow()’* functions now work for images
  or colour channels with a single value: the normalized values are 0
  (or the *‘min_value’* of *‘norm_matrix_range()’*) and no longer NaN. A
  missing pixel no longer gives an error in *‘edge_detection()’*.
- The *‘RGB_to_HSV()’* function now returns a saturation of 0 (before,
  NaN) for black pixels, and gives an error if the image does not have 3
  channels. The documentation now includes the formulas and the units.
- I fixed the *‘RGB_to_Lab()’* function. **Results can change**: an
  image with values from 0 to 1, as returned by *‘readImage()’*, now
  gives the same colours as the image multiplied by 255 (before, all
  values were 0, except for pixels of exactly 1), decimals of images
  with values from 0 to 255 are no longer cut off, and a missing pixel
  is missing in the output. An array that does not have 3 channels now
  gives an error.
- The *‘superpixel_bbox()’* function now works for any labels, such as
  the labels of a cropped image or labels that start at 1 (before, they
  gave an error), and its time no longer grows with the number of
  labels. The *‘superpixel_bbox_subset()’* function gives a clear error
  if none of the labels exists and a warning if only some of them exist.
  The bounding boxes do not change.
- The *‘load_binary()’* function now gives an error if the file does not
  exist or can not be read (before, it returned an empty matrix).
- I fixed the *‘writeImage()’* function for images with values from 0 to
  255, such as the output of *‘resizeImage()’*: the values are now
  divided by 255 before they are saved (before, the function saved a
  wrong image without an error or a warning). Images with values from 0
  to 1 are saved as before. **Results can change**: an image with
  negative values or with values above 255 now gives an error, because
  it was not saved correctly (*‘NormalizeObject()’* brings the values to
  the range 0 to 1).
- More than one C++ file of another package can now include the C++
  headers of this package (before, the linker stopped with multiple
  definitions).
- I removed the `SystemRequirements` from the DESCRIPTION file.

## OpenImageR 1.3.0

CRAN release: 2023-07-08

- I updated the README.md file related to
  “\[\[Rcpp::plugins(cpp11)\]\]”, which was removed in the previous
  version
- I fixed a bug in the internal *‘func_chech_range()’* function (see
  issue: <https://github.com/mlampros/OpenImageR/issues/28>)

## OpenImageR 1.2.9

CRAN release: 2023-05-20

- I added an exception in the test-file *“test-norm_matrix_range.R”*
  related to Mac OSx and Power-PC (see issue:
  <https://github.com/mlampros/OpenImageR/issues/27>)
- I removed the “CXX_STD = CXX11” from the “Makevars” files, and the
  “\[\[Rcpp::plugins(cpp11)\]\]” from the
  “extract_inst_folder_headers.cpp” file due to the following NOTE from
  CRAN, “NOTE Specified C++11: please drop specification unless
  essential” (see also:
  <https://www.tidyverse.org/blog/2023/03/cran-checks-compiled-code/#note-regarding-systemrequirements-c11>)
- I removed the ‘-mthreads’ compilation flags from the Makevars.win file
  because I received a CRAN NOTE

## OpenImageR 1.2.8

CRAN release: 2022-12-18

- I added the *‘verify_image_extension()’* function to verify that the
  image path file extensions are supported from the OpenImageR package
  (see issue: <https://github.com/mlampros/OpenImageR/issues/25>)

## OpenImageR 1.2.7

CRAN release: 2022-10-28

- I updated the output error message in all cases of 3-dimensional
  images where the third dimension had to be equal to 3

## OpenImageR 1.2.6

CRAN release: 2022-10-01

- The “delationErosion” function will be replaced with the
  “dilationErosion” function in version 1.3.0, because the name of the
  algorithm was wrong (‘delation’ actually corresponds to ‘dilation’).
  See issue <https://github.com/mlampros/OpenImageR/issues/24>

## OpenImageR 1.2.5

CRAN release: 2022-08-24

- I fixed the (debian, fedora) *clang14* warning: “use of bitwise ‘&’
  with boolean operands”

## OpenImageR 1.2.4

CRAN release: 2022-08-17

- I fixed a *clang-UBSAN* warning related to the *warpAffine()* and
  *warpAffine_2d()* functions of the *OpenImageRheader.h* file (this
  warning was visible in the checks of the *fastGLCM* R package)

## OpenImageR 1.2.3

CRAN release: 2022-08-08

- I’ve added the *getAffineTransform()* and *warpAffine()* functions
- I’ve added the *Warp_Affine* vignette explaining the functionality of
  the included functions
- I’ve added tests for the *getAffineTransform()* and *warpAffine()*
  functions
- I updated the *COPYRIGHTS* and *CITATION* files
- I modified the *imageShow()* function by adding the *clear_viewer*
  parameter. If this parameter is TRUE then the previous image will be
  removed in the viewer before displaying the next one

## OpenImageR 1.2.2

CRAN release: 2022-06-07

- I’ve modified the *‘plot_multi_images()’* method of the
  *GaborFeatureExtract* R6 class by adding the *titles* and the *axes*
  parameters.

## OpenImageR 1.2.1

CRAN release: 2022-01-27

- I’ve fixed an mistake in the code of the *RGB_to_HSV()* function in
  the *inst/include/OpenImageRheader.h* file related to an StackOverflow
  issue (`https://stackoverflow.com/q/70183472`)
- I’ve added the *‘normalize_pixels’* parameter to the *‘resizeImage()’*
  function and I’ve set it to FALSE so that output pixel values are not
  normalized by default

## OpenImageR 1.2.0

CRAN release: 2021-09-10

- I’ve modified the *resize_nearest_rcpp()* function in the
  *inst/include/OpenImageRheader.h* file by adding a warning in case
  that the input parameters *width* and *height* do not match with the
  output *width* and *height*. See the [issue
  21](https://github.com/mlampros/OpenImageR/issues/21) in the
  OpenImageR Github repository. Moreover, I’ve added tests for the case
  that the *resizeImage(method = “nearest”)* function gives a warning.

## OpenImageR 1.1.9

CRAN release: 2021-05-21

- I fixed the error in the CRAN results due to mistakes in creation of
  matrices and arrays in the test (testthat) files.

## OpenImageR 1.1.8

CRAN release: 2021-05-04

- I’ve added the *CITATION* file in the *inst* directory

## OpenImageR 1.1.7

CRAN release: 2020-06-18

- I fixed an error in the *‘equal_spaced’* version of the
  *crop_image_secondary()* function
- I fixed invalid URL’s (both in R scripts and vignettes)
- I added the *superpixel_bbox()* function which returns the bounding
  box boundaries for the superpixels
- I added the *superpixel_bbox_subset()* function which returns the
  bounding box boundaries of a subset of superpixels
- I added the *padding()* function, which allows a user to pad / extend
  a matrix or array using a specified value

## OpenImageR 1.1.6

CRAN release: 2019-12-01

- I renamed the *load_3d_binary* to *load_binary* and now a user can
  load either a 2- or a 3-dimensional object. I also fixed a bug in the
  function.
- I modified the *superpixels* function, so that it can take
  2-dimensional objects too (matrices) besides 3-dimensional images (no
  need to convert to 3-dimensional outside of the function).
- I added the parameter *vectorize_magnitude* to the
  *gabor_feature_extraction* method of the *GaborFeatureExtract* R6
  class. In case that the *vectorize_magnitude* parameter is set to
  FALSE the user will receive the magnitude in form of a matrix ( for
  instance if the *scales* parameter is set to 2 and the (rows, cols) of
  the image are (128, 128) then the resulted magnitude will be a list of
  length 2 where each sublist will be a matrix with dimensions
  (128, 128) (pixel-wise magnitude values) )
- I modified the *meshgrid_x()* and *meshgrid_y()* Rcpp functions and
  now they return faster as before
- I modified the check-input-data-cases for the *RGB_to_Lab* and
  *RGB_to_HSV*
- I fixed the *“failure: the condition has length \> 1”* CRAN error
  which appeared mainly due to the misuse of the base *class()* function
  in multiple code snippets in the package (for more info on this matter
  see:
  <https://developer.r-project.org/Blog/public/2019/11/09/when-you-think-class.-think-again/index.html>)

## OpenImageR 1.1.5

CRAN release: 2019-02-10

- I renamed the internal function *norm_range_gauss* to
  *norm_matrix_range*. Now, the *norm_matrix_range* function is
  accessible when loading the OpenImageR package. Moreover, I excluded
  rounding \[ round() \], which occured by default in the
  *norm_range_gauss* function.

## OpenImageR 1.1.4

CRAN release: 2019-01-07

- I fixed the duplicated vignette title warning

## OpenImageR 1.1.3

CRAN release: 2018-12-09

- I fixed a documentation error as suggested in [issue
  11](https://github.com/mlampros/OpenImageR/issues/11) of the
  OpenImageR Github repository (converted radians to degrees in all
  scripts of the OpenImageR package).

## OpenImageR 1.1.2

CRAN release: 2018-11-08

- I converted the OpenImageR package to a header-only package, so that
  Rcpp functions can be called from another R package.
- I added the *SLIC* and *SLICO* superpixel algorithms as header files
  and as a function (*superpixels()*) which can be called from within R.
- I added the *load_3d_binary()* function in case that a user intends to
  load 3d-image data from a binary file (as is the case when a user
  writes data when using the *superpixels()* function).
- I added the RGB (Red-Green-Blue) to LAB (Lightness,
  A-colour-dimension, B-colour-dimension) colour conversion
  (*RGB_to_Lab()*).
- I added the RGB (Red-Green-Blue) to HSV (Hue, Saturation, Value)
  colour conversion (*RGB_to_HSV()*).
- I added the vignette “Image_segmentation_superpixels_clustering.Rmd”

## OpenImageR 1.1.1

CRAN release: 2018-08-22

- I modified the *rotate_nearest_bilinear* Rcpp function in the
  *utils.cpp* file to fix the ASAN-gcc error.

## OpenImageR 1.1.0

CRAN release: 2018-08-07

- I fixed the ASAN-gcc error.
- I commented 3 test cases for the Solaris OS, otherwise it gives an
  error (see the comments in the *test-gabor.R* tests file).
- I updated the Vignette *Gabor Feature extraction*.

## OpenImageR 1.0.9

CRAN release: 2018-08-03

I added the *GaborFeatureExtract* R6 class, which as the name suggests
extracts Gabor features from images (I updated the documentation and
Vignettes too)

## OpenImageR 1.0.8

CRAN release: 2018-01-16

I added the *DARMA_64BIT_WORD* flag in the Makevars file to allow the
package processing big datasets

## OpenImageR 1.0.7

CRAN release: 2017-10-30

I removed the *threads* parameter from the *Augmentation* function as
there is no significant improvement (in execution speed) between a
threaded and a non-threaded version. I modified the *OpenMP* clauses of
the .cpp files to address the ASAN errors.

## OpenImageR 1.0.6

CRAN release: 2017-05-06

I fixed a bug in the *translation_mat* function of the *utils.cpp*
source file (<https://github.com/mlampros/OpenImageR/issues/6> and
<https://github.com/mlampros/OpenImageR/issues/7>). Moreover, I added
the *padded_value* parameter in the *translation* and *Augmentation* R
functions to allow the user to adjust the shifted values ( in case that
*shift_rows* or *shift_cols* is not 0 ). The *padded_value* parameter
can take either a numeric value or a numeric vector depending on the
dimensions of the image. Previously, the shifted values were replaced by
default with 0.

## OpenImageR 1.0.5

CRAN release: 2017-04-17

I fixed a bug in the *dhash* function according to the
[Changelog](https://github.com/JohannesBuchner/imagehash) of the
imagehash python library. Moreover, I added a function to round float
numbers in the *image_hashing.cpp* source file, otherwise by creating
hash values using the *bilinear* interpolation method the returned
values are incorrect.

## OpenImageR 1.0.4

CRAN release: 2017-02-11

I modified the R script files to accept extension types similar to .tiff
such as .tif, .TIFF or .TIF

## OpenImageR 1.0.3

CRAN release: 2017-01-07

I modified the Augmentation function to correct an issue which occured
due to the zca_comps parameter

## OpenImageR 1.0.2

CRAN release: 2016-07-11

I did OpenMP optional for all cpp files due to the fact that the OSX OS
does not currently support openMP ( r-devel-osx-x86_64-clang )

I removed the floor() function from the lines 45, 46 of the
hog_features.cpp, because otherwise Solaris OS throws the following
error:

- error: call of overloaded ???floor(int)??? is ambiguous

I can not fix the following error in the hog_features.cpp file for the
r-oldrel-windows platform as it has either to do with the RcppArmadillo
version or is GCC specific,

- error: could not convert ‘{{-0x00000000000000001, 0, 1},
  {-0x00000000000000002, 0, 2}, {-0x00000000000000001, 0, 1}}’ from ‘’
  to ‘arma::mat {aka arma::Mat}’

Platforms, which support newer versions of GCC (GCC \>= 4.9.0) and a
recent version of RcppArmadillo (\>= 0.7) do not throw such an error.

## OpenImageR 1.0.1

CRAN release: 2016-07-09

I modified the Makevars files, so that OpenImageR can be installed
error-free in the following OS’s,

- r-devel-osx-x86_64-clang
- r-patched-solaris-sparc
- r-patched-solaris-x86
- r-oldrel-windows-ix86+x86_64

## OpenImageR 1.0.0
