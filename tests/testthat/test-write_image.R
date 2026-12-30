context('Test writing images')


testthat::test_that("if the file_name is not a valid path it returns an error", {

  x = matrix(100, 10, 10)

  testthat::expect_error( writeImage(x, 5) )
})


testthat::test_that("if the input is not a valid path it returns an error", {

  x = list(matrix(100, 10, 10))

  testthat::expect_error( writeImage(x, 'file.png') )
})


testthat::test_that("if the file_name is not a valid path it returns an error", {

  x = matrix(100, 10, 10)

  testthat::expect_error( writeImage(x, '/home/my_image') )
})


# the values are between 0 and 1, as writePNG(), writeJPEG() and writeTIFF() expect

testthat::test_that("writeImage saves a .png successfully", {

  x = matrix(0.5, 10, 10)

  sav = writeImage(x, 'SAV_DEL.png')

  file.remove('SAV_DEL.png')

  testthat::expect_silent( sav )
})


testthat::test_that("writeImage saves a .png successfully, in case of data frame", {

  x = data.frame(matrix(0.5, 10, 10))

  sav = writeImage(x, 'SAV_DEL.png')

  file.remove('SAV_DEL.png')

  testthat::expect_silent( sav )
})


testthat::test_that("writeImage saves a .jpg successfully", {

  x = matrix(0.5, 10, 10)

  sav = writeImage(x, 'SAV_DEL.jpg')

  file.remove('SAV_DEL.jpg')

  testthat::expect_silent( sav )
})


testthat::test_that("writeImage saves a .jpeg successfully", {

  x = array(runif(300), dim = c(10, 10, 3))

  sav = writeImage(x, 'SAV_DEL.jpeg')

  file.remove('SAV_DEL.jpeg')

  testthat::expect_silent( sav )
})


testthat::test_that("writeImage saves a .tiff successfully", {

  x = matrix(0.5, 10, 10)

  sav = writeImage(x, 'SAV_DEL.tiff')

  file.remove('SAV_DEL.tiff')

  testthat::expect_silent( sav )
})


# saves an image and reads it again, for a matrix only the first channel

save_and_read = function(x, ext, ...) {

  path = tempfile(fileext = paste0('.', ext))
  on.exit(unlink(path))
  writeImage(x, path, ...)
  y = readImage(path)
  if (length(dim(x)) == 2 && length(dim(y)) == 3) y = y[, , 1]
  y
}


testthat::test_that("an image with values from 0 to 255 is saved like the same image with values from 0 to 1", {

  set.seed(1)
  images = list(matrix(sample(0:255, 400, replace = TRUE), 20, 20),
                array(sample(0:255, 1200, replace = TRUE), dim = c(20, 20, 3)))

  for (x in images) {
    for (ext in c('png', 'jpg', 'jpeg', 'tiff', 'tif')) {

      testthat::expect_equal( save_and_read(x, ext), save_and_read(x / 255, ext), info = ext )
    }

    testthat::expect_equal( save_and_read(x, 'png'), x / 255 )
    testthat::expect_equal( save_and_read(x, 'tiff'), x / 255, tolerance = 1 / 255 )
  }

  testthat::expect_equal( save_and_read(data.frame(images[[1]]), 'png'), images[[1]] / 255 )
})


testthat::test_that("the output of resizeImage() and superpixels() is saved correctly", {

  im = readImage(system.file("tmp_images", "landscape.jpg", package = "OpenImageR"))

  for (method in c('nearest', 'bilinear')) {

    res = resizeImage(im, 60, 60, method)
    testthat::expect_true( max(res) > 1 )
    testthat::expect_lte( max(abs(save_and_read(res, 'png') - res / 255)), 0.5 / 255 + 1e-8 )
    testthat::expect_equal( save_and_read(res, 'png'), save_and_read(resizeImage(im, 60, 60, method, normalize_pixels = TRUE), 'png') )
  }

  res = suppressWarnings(superpixels(im, 'slic', 100, 20, return_slic_data = TRUE)$slic_data)
  testthat::expect_equal( save_and_read(res, 'png'), round(res) / 255 )
})


testthat::test_that("values from 0 to 1 are saved as they are, also with rounding errors at the limits", {

  x = matrix(seq(0, 1, length.out = 256), 16, 16)
  testthat::expect_equal( save_and_read(x, 'png'), x )

  y = x
  y[1, 1] = -1e-12
  y[16, 16] = 1 + 1e-12
  for (ext in c('png', 'jpg', 'tiff')) testthat::expect_equal( save_and_read(y, ext), save_and_read(x, ext), info = ext )

  testthat::expect_equal( save_and_read(matrix(1, 5, 5), 'png'), matrix(1, 5, 5) )
  testthat::expect_equal( save_and_read(matrix(0, 5, 5), 'png'), matrix(0, 5, 5) )
})


testthat::test_that("values below 0 or above 255 give an error and no file is saved", {

  for (x in list(matrix(c(-0.5, 0.2, 0.7, 1), 2, 2), matrix(c(-3, 100, 200, 255), 2, 2), matrix(c(0, 100, 200, 256), 2, 2), matrix(c(0, 0.5, 1, Inf), 2, 2))) {
    for (ext in c('png', 'jpg', 'tiff')) {

      path = tempfile(fileext = paste0('.', ext))
      testthat::expect_error( writeImage(x, path), 'range 0 to 1 or 0 to 255' )
      testthat::expect_false( file.exists(path) )
    }
  }

  testthat::expect_silent( save_and_read(NormalizeObject(matrix(c(-3, 100, 200, 300), 2, 2)), 'png') )
})
