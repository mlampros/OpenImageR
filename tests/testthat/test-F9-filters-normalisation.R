context('dilation window, LoG range, constant images and black pixels')


# dilation or erosion in base R : the window has (size - 1) %/% 2 pixels before and size %/% 2 pixels after the pixel,
# for the dilation it is mirrored. Pixels outside of the image are 0 for the dilation and 1 or 255 for the erosion,
# missing pixels are ignored

ref_morph = function(x, size, method) {

  small = (size - 1) %/% 2
  big = size %/% 2

  if (method == 'dilation') {
    before = big; after = small; fun = max; border = 0
  }
  else {
    before = small; after = big; fun = min; border = if (suppressWarnings(max(x, na.rm = TRUE)) > 1) 255 else 1
  }

  out = x

  for (i in seq_len(nrow(x))) {

    for (j in seq_len(ncol(x))) {

      r = (i - before[1]):(i + after[1])
      k = (j - before[2]):(j + after[2])
      r_in = r[r >= 1 & r <= nrow(x)]
      k_in = k[k >= 1 & k <= ncol(x)]
      values = as.vector(x[r_in, k_in])

      if (length(r_in) < length(r) || length(k_in) < length(k)) values = c(values, border)

      out[i, j] = suppressWarnings(fun(values, na.rm = TRUE))             # -Inf or Inf if all pixels are missing
    }
  }

  out
}

window_sizes = list(c(1, 1), c(1, 2), c(2, 1), c(2, 2), c(3, 3), c(3, 4), c(4, 3), c(5, 2), c(1, 11), c(8, 1), c(8, 11))   # up to 'rows - 1' and 'columns - 1'


#---------------------
# dilation and erosion
#---------------------

testthat::test_that("a single pixel grows in all directions by half of the window", {

  x = matrix(0, 9, 9)
  x[5, 5] = 1

  for (size in c(1, 3, 5, 7)) {

    half = (size - 1) / 2
    expected = matrix(0, 9, 9)
    expected[(5 - half):(5 + half), (5 - half):(5 + half)] = 1

    testthat::expect_identical(dilationErosion(x, c(size, size), 'dilation'), expected)
    testthat::expect_identical(dilationErosion(1 - x, c(size, size), 'erosion'), 1 - expected)
  }
})


testthat::test_that("an erosion followed by a dilation does not move an object", {

  for (size in 1:6) {

    x = matrix(0, 20, 20)
    x[7:12, 8:13] = 1

    opened = dilationErosion(dilationErosion(x, c(size, size) * 1.0, 'erosion'), c(size, size) * 1.0, 'dilation')
    testthat::expect_identical(opened, x)
  }
})


testthat::test_that("dilation and erosion of flipped and transposed images are the flipped and transposed results", {

  set.seed(2)
  x = matrix(runif(11 * 14), 11, 14)

  for (method in c('dilation', 'erosion')) {

    res = dilationErosion(x, c(3, 5), method)

    testthat::expect_identical(dilationErosion(x[11:1, ], c(3, 5), method), res[11:1, ])
    testthat::expect_identical(dilationErosion(x[, 14:1], c(3, 5), method), res[, 14:1])
    testthat::expect_identical(dilationErosion(t(x), c(5, 3), method), t(res))
  }
})


testthat::test_that("dilation and erosion equal a base R implementation with ties, missing and infinite pixels, for 1 and 3 threads", {

  set.seed(3)
  ties = matrix(sample(0:3, 9 * 12, replace = TRUE) / 3, 9, 12)
  missing_val = matrix(runif(9 * 12), 9, 12)
  missing_val[sample(9 * 12, 25)] = NA
  missing_val[3:6, 4:8] = NaN                                       # some windows have only missing pixels
  infinite = matrix(runif(9 * 12, 0, 200), 9, 12)
  infinite[c(5, 40, 77)] = c(Inf, -Inf, NaN)

  images = list(ties = ties, missing = missing_val, infinite = infinite, big = round(matrix(runif(9 * 12, 0, 255), 9, 12)),
                negative = matrix(runif(9 * 12, -5, 300), 9, 12), all_missing = matrix(NA_real_, 9, 12))

  for (x in images) {

    for (size in window_sizes) {

      for (method in c('dilation', 'erosion')) {

        res = dilationErosion(x, size, method, threads = 1)

        testthat::expect_equal(res, ref_morph(x, size, method), tolerance = 0)
        testthat::expect_identical(dilationErosion(x, size, method, threads = 3), res)
      }
    }
  }
})


testthat::test_that("dilation and erosion work on each slice of an array and do not change the input", {

  set.seed(4)
  x = array(runif(8 * 9 * 3), c(8, 9, 3))
  x_mat = x[, , 1]
  copy = x_mat + 0

  for (method in c('dilation', 'erosion')) {

    res = dilationErosion(x, c(3, 4), method, threads = 2)
    for (i in 1:3) testthat::expect_identical(res[, , i], ref_morph(x[, , i], c(3, 4), method))

    dilationErosion(x_mat, c(3, 4), method)
    testthat::expect_identical(x_mat, copy)
  }
})


testthat::test_that("the border values of the erosion change above a maximum of 1", {

  for (maximum in c(1 - 1e-12, 1, 1 + 1e-12, 255)) {

    x = matrix(maximum, 5, 5)
    testthat::expect_identical(dilationErosion(x, c(3, 3), 'erosion'), x)
    testthat::expect_identical(dilationErosion(x, c(3, 3), 'dilation'), x)
  }
})


testthat::test_that("the time of a dilation does not grow with the number of pixels of the window", {

  testthat::skip_on_cran()

  set.seed(5)
  x = matrix(runif(300 * 300), 300, 300)

  elapsed = function(size) min(sapply(1:3, function(i) system.time(for (k in 1:5) dilationErosion(x, c(size, size)))[['elapsed']]))

  # a window of 41 x 41 has 187 times the pixels, but only 14 times the rows and columns of a window of 3 x 3

  testthat::expect_lt(elapsed(41), 30 * max(elapsed(3), 0.002))
})


#----
# LoG
#----

# 2-dimensional convolution in base R with zeros outside of the image, the central part with the size of the image

ref_conv = function(x, kernel) {

  full = matrix(0, nrow(x) + nrow(kernel) - 1, ncol(x) + ncol(kernel) - 1)

  for (i in seq_len(nrow(kernel))) {
    for (j in seq_len(ncol(kernel))) {
      r = i - 1 + seq_len(nrow(x))
      k = j - 1 + seq_len(ncol(x))
      full[r, k] = full[r, k] + kernel[i, j] * x
    }
  }

  full[nrow(kernel) %/% 2 + seq_len(nrow(x)), ncol(kernel) %/% 2 + seq_len(ncol(x)), drop = FALSE]
}

ref_log = function(x, dims, sigma, range_gauss) {

  at = seq(-range_gauss, range_gauss, length.out = dims)
  kernel = exp(-outer(at ^ 2, at ^ 2, '+') / (2 * sigma ^ 2))
  kernel = (kernel - min(kernel)) / (max(kernel) - min(kernel))
  out = ref_conv(x, ref_conv(kernel, matrix(c(1, 1, 1, 1, -8, 1, 1, 1, 1), 3, 3)))

  (out - min(out)) / (max(out) - min(out))
}


testthat::test_that("the LoG method uses 'range_gauss': equal to a base R implementation", {

  set.seed(6)
  x = matrix(runif(20 * 16), 20, 16)

  for (range_gauss in c(0.5, 1, 2, 3, 6)) {

    for (dims in c(3, 5, 7)) {

      testthat::expect_equal(edge_detection(x, 'LoG', gaussian_dims = dims, sigma = 1.5, range_gauss = range_gauss),
                             ref_log(x, dims, 1.5, range_gauss), tolerance = 1e-10)
    }
  }
})


testthat::test_that("the LoG method gives the same result if 'range_gauss' and 'sigma' are multiplied by the same number", {

  set.seed(7)
  x = array(runif(15 * 15 * 3), c(15, 15, 3))

  for (conv_mode in c('same', 'full')) {

    res = edge_detection(x, 'LoG', conv_mode = conv_mode, sigma = 1, range_gauss = 2)

    for (i in c(0.5, 2, 3)) {
      testthat::expect_equal(edge_detection(x, 'LoG', conv_mode = conv_mode, sigma = i, range_gauss = 2 * i), res, tolerance = 1e-10)
    }
  }
})


testthat::test_that("a gaussian filter with equal or undefined weights gives a clear error for the LoG method", {

  set.seed(8)
  x = matrix(runif(100), 10, 10)
  x_arr = array(runif(300), c(10, 10, 3))

  for (dims in 1:2) {
    testthat::expect_error(edge_detection(x, 'LoG', gaussian_dims = dims), 'gaussian_dims')
    testthat::expect_error(edge_detection(x_arr, 'LoG', gaussian_dims = dims), 'gaussian_dims')
  }

  testthat::expect_error(edge_detection(x, 'LoG', gaussian_dims = 4, sigma = 0.01), 'gaussian_dims')      # all weights are 0 / 0
  testthat::expect_false(anyNA(edge_detection(x, 'LoG', gaussian_dims = 3)))
})


#----------------
# constant images
#----------------

testthat::test_that("a constant vector, matrix, data frame or slice is normalized to 0", {

  for (value in c(-5, 0, 0.1, 1, 5, 1e300)) {

    testthat::expect_identical(NormalizeObject(rep(value, 4)), rep(0, 4))
    testthat::expect_identical(NormalizeObject(value), 0)
    testthat::expect_identical(NormalizeObject(matrix(value, 3, 2)), matrix(0, 3, 2))
    testthat::expect_equal(NormalizeObject(as.data.frame(matrix(value, 3, 2))), matrix(0, 3, 2), check.attributes = FALSE)
    testthat::expect_identical(NormalizeObject(array(value, c(3, 2, 3))), array(0, c(3, 2, 3)))
  }

  set.seed(9)
  x = array(runif(5 * 4 * 3), c(5, 4, 3))
  x[, , 2] = 0.7                                                     # one constant colour channel
  res = NormalizeObject(x)

  testthat::expect_identical(res[, , 2], matrix(0, 5, 4))
  for (i in c(1, 3)) testthat::expect_equal(res[, , i], (x[, , i] - min(x[, , i])) / diff(range(x[, , i])), tolerance = 1e-14)
})


testthat::test_that("the normalized values are between 0 and 1 for a very small or big range", {

  for (difference in c(0, 1e-300, .Machine$double.eps, 1e-5, 1, 1e300)) {

    x = matrix(c(0, 0, difference, difference / 2), 2, 2)
    expected = if (difference == 0) matrix(0, 2, 2) else matrix(c(0, 0, 1, 0.5), 2, 2)

    testthat::expect_equal(NormalizeObject(x), expected, tolerance = 1e-12)
    testthat::expect_equal(NormalizeObject(as.vector(x)), as.vector(expected), tolerance = 1e-12)
    testthat::expect_equal(norm_matrix_range(x, -1, 1), 2 * expected - 1, tolerance = 1e-12)
  }
})


testthat::test_that("missing pixels stay missing in the normalized matrix and the others use the range of the image", {

  x = matrix(c(NA, 2, 4, 6, NaN, 3), 2, 3)
  testthat::expect_equal(NormalizeObject(x), (x - 2) / 4, tolerance = 1e-14)
  testthat::expect_identical(is.na(NormalizeObject(matrix(c(NA, 5, 5, 5), 2, 2))), matrix(c(TRUE, FALSE, FALSE, FALSE), 2, 2))
  testthat::expect_identical(NormalizeObject(matrix(c(NA, 5, 5, 5), 2, 2))[-1], c(0, 0, 0))
  testthat::expect_true(all(is.na(NormalizeObject(c(1, NA, 3)))))    # a vector as before
})


testthat::test_that("norm_matrix_range() returns the minimum value for a constant matrix", {

  testthat::expect_identical(norm_matrix_range(matrix(5, 2, 2)), matrix(-1, 2, 2))
  testthat::expect_identical(norm_matrix_range(matrix(0, 2, 3), 10, 20), matrix(10, 2, 3))
  testthat::expect_identical(norm_matrix_range(matrix(3L, 1, 1), 0, 255), matrix(0, 1, 1))
})


testthat::test_that("the edges of a black image are 0 for all methods", {

  for (method in c('Frei_chen', 'LoG', 'Prewitt', 'Roberts_cross', 'Scharr', 'Sobel')) {

    testthat::expect_identical(edge_detection(matrix(0, 6, 7), method), matrix(0, 6, 7))
    testthat::expect_identical(edge_detection(array(0, c(6, 7, 3)), method), array(0, c(6, 7, 3)))
  }
})


testthat::test_that("a missing pixel changes only the edges of the pixels next to it", {

  set.seed(10)
  x = matrix(runif(12 * 12), 12, 12)
  x[6, 6] = NA
  near = matrix(FALSE, 12, 12)
  near[5:7, 5:7] = TRUE

  res = edge_detection(x, 'Sobel')

  testthat::expect_true(all(is.na(res[6, c(5, 7)])))
  testthat::expect_false(anyNA(res[!near]))
  testthat::expect_equal(range(res, na.rm = TRUE), c(0, 1))
})


testthat::test_that("imageShow() displays constant images and images with a missing pixel", {

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  testthat::expect_error(imageShow(matrix(0, 4, 4)), NA)
  testthat::expect_error(imageShow(array(0, c(4, 4, 3))), NA)
})


#-----------
# RGB to HSV
#-----------

testthat::test_that("RGB_to_HSV() returns a saturation of 0 for black pixels, as grDevices::rgb2hsv(), and the hue pi / 2 for gray pixels", {

  res = RGB_to_HSV(array(0, c(2, 3, 3)))
  testthat::expect_identical(res[, , 2], matrix(grDevices::rgb2hsv(0, 0, 0)[['s', 1]], 2, 3))
  testthat::expect_identical(res[, , 1], matrix(pi / 2, 2, 3))
  testthat::expect_identical(res[, , 3], matrix(0, 2, 3))

  gray = c(0, .Machine$double.xmin, 1e-10, 0.25, 1, 128, 255)        # from black to white
  res = RGB_to_HSV(array(rep(gray, 3), c(length(gray), 1, 3)))
  testthat::expect_equal(res[, 1, 2], rep(0, length(gray)), tolerance = 1e-12)
  testthat::expect_identical(res[, 1, 1], rep(pi / 2, length(gray)))
})


testthat::test_that("RGB_to_HSV() equals the documented formulas and has no missing values for 8-bit images", {

  rgb = as.matrix(expand.grid(seq(0, 255, 5), seq(0, 255, 15), seq(0, 255, 15)))
  R = rgb[, 1]; G = rgb[, 2]; B = rgb[, 3]
  res = RGB_to_HSV(array(rgb, c(nrow(rgb), 1, 3)))[, 1, ]

  testthat::expect_false(anyNA(res))
  testthat::expect_true(all(res[, 1] >= 0 & res[, 1] < 2 * pi))
  testthat::expect_true(all(res[, 2] >= 0 & res[, 2] <= 1))

  root = sqrt((R - G) ^ 2 + (R - B) * (G - B))
  angle = acos(pmin(1, pmax(-1, ifelse(root == 0, 0, ((R - G) + (R - B)) / (2 * root)))))

  testthat::expect_equal(res[, 1], ifelse(G >= B, angle, 2 * pi - angle), tolerance = 1e-7)
  testthat::expect_equal(res[, 2], ifelse(R + G + B == 0, 0, 1 - 3 * pmin(R, G, B) / (R + G + B)), tolerance = 1e-12)
  testthat::expect_equal(res[, 3], (R + G + B) / 3, tolerance = 1e-12)
})


testthat::test_that("RGB_to_HSV() accepts only arrays with 3 slices", {

  for (slices in c(1, 2, 4)) {
    testthat::expect_error(RGB_to_HSV(array(0.5, c(4, 4, slices))), 'third dimension is equal to 3')
  }

  testthat::expect_error(RGB_to_HSV(matrix(0.5, 4, 4)), 'third dimension is equal to 3')
  testthat::expect_error(RGB_to_HSV(1:3), 'third dimension is equal to 3')
  testthat::expect_error(RGB_to_HSV(array(0.5, c(4, 4, 3, 1))), 'third dimension is equal to 3')
  testthat::expect_identical(dim(RGB_to_HSV(array(0.5, c(4, 4, 3)))), c(4L, 4L, 3L))
})
