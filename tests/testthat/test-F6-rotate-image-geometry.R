context("rotateImage(): pixel centres, bilinear weights, size of mode 'full', direction")


random_image = function(rows, columns, seed) {

  set.seed(seed)
  matrix(as.double(sample(1:255, rows * columns, replace = TRUE)), rows, columns)
}

# counter-clockwise quarter turns in base R

turn = function(m, quarters) {

  for (i in seq_len(quarters)) m = t(m)[ncol(m):1, , drop = FALSE]
  m
}

full_size = function(n, m, angle) {

  a = angle * pi / 180
  round(c(n * abs(cos(a)) + m * abs(sin(a)), n * abs(sin(a)) + m * abs(cos(a))))
}

# base R implementation with complex numbers (x to the right, y upwards, both from the centre of the image): the input
# position of each output pixel is found by turning it clockwise. 'ties' marks the pixels where rounding errors decide

reference = function(img, angle, method, rows = nrow(img), columns = ncol(img)) {

  n = nrow(img)
  m = ncol(img)

  z = outer(seq_len(rows), seq_len(columns), function(r, k) complex(real = k - (columns + 1) / 2, imaginary = (rows + 1) / 2 - r))
  z = z * exp(complex(imaginary = -angle * pi / 180))

  r = (n + 1) / 2 - Im(z)
  k = (m + 1) / 2 + Re(z)

  inside = r >= 0.5 & r < n + 0.5 & k >= 0.5 & k < m + 0.5
  border = pmin(abs(r - 0.5), abs(r - n - 0.5), abs(k - 0.5), abs(k - m - 0.5)) < 1e-6
  half = abs(r - floor(r) - 0.5) < 1e-6 | abs(k - floor(k) - 0.5) < 1e-6

  out = matrix(0, rows, columns)

  if (method == 'nearest') {

    out[inside] = img[cbind(pmin(pmax(round(r[inside]), 1), n), pmin(pmax(round(k[inside]), 1), m))]
    return(list(values = out, ties = border | half))
  }

  # weight of every input pixel: the product of two triangles, after the position is moved into the range of the pixel centres

  triangle = function(p, size) outer(pmin(pmax(p, 1), size), seq_len(size), function(a, b) pmax(1 - abs(a - b), 0))

  out[inside] = rowSums((triangle(r[inside], n) %*% img) * triangle(k[inside], m))
  list(values = out, ties = border)
}

sizes = list(c(1, 1), c(1, 9), c(9, 1), c(2, 2), c(7, 7), c(8, 8), c(6, 11), c(12, 5))
angles = c(0.5, 10, 30, 44, 45, 46, 60, 89.5, 90.5, 135, 160, 200, 225, 269, 271, 300, 359.5)


testthat::test_that("0 and 360 degrees return the image", {

  for (size in sizes) for (method in c('nearest', 'bilinear')) for (mode in c('same', 'full')) for (angle in c(0, 360)) {

    img = random_image(size[1], size[2], 1)
    testthat::expect_identical(rotateImage(img, angle, method, mode), img)
  }
})


testthat::test_that("90, 180 and 270 degrees are exact counter-clockwise turns", {

  for (size in sizes) for (method in c('nearest', 'bilinear')) for (quarters in 1:3) {

    img = random_image(size[1], size[2], 2)
    testthat::expect_identical(rotateImage(img, 90 * quarters, method, 'full'), turn(img, quarters))
  }

  for (n in c(1, 2, 7, 8)) for (method in c('nearest', 'bilinear')) for (quarters in 1:3) {

    img = random_image(n, n, 3)
    testthat::expect_identical(rotateImage(img, 90 * quarters, method, 'same'), turn(img, quarters))
  }
})


testthat::test_that("an angle just below or above a quarter turn gives the same image as the quarter turn", {

  img = random_image(8, 8, 12)

  for (mode in c('same', 'full')) for (quarters in 0:4) for (shift in c(-1e-6, -1e-13, 1e-13, 1e-6)) {

    angle = 90 * quarters + shift
    if (angle < 0 || angle > 360) next

    testthat::expect_identical(rotateImage(img, angle, 'nearest', mode), turn(img, quarters))
    testthat::expect_equal(rotateImage(img, angle, 'bilinear', mode), turn(img, quarters), tolerance = 1e-6)
  }

  testthat::expect_error(rotateImage(img, -1e-6), 'valid angles')
  testthat::expect_error(rotateImage(img, 360 + 1e-6), 'valid angles')
})


testthat::test_that("a quarter turn of mode 'same' keeps the middle of an image that is not square", {

  # rows and columns both even: the 4 x 4 middle of the turned 10 x 4 image

  img = random_image(4, 10, 4)

  for (method in c('nearest', 'bilinear')) {

    res = rotateImage(img, 90, method)
    testthat::expect_identical(res[, 4:7], turn(img, 1)[4:7, ])
    testthat::expect_true(all(res[, -(4:7)] == 0))
  }

  # one even, one odd: the pixels are still only moved, each at most once, and every row of the image is there

  img = matrix(as.double(1:44), 4, 11)

  for (method in c('nearest', 'bilinear')) for (angle in c(90, 270)) {

    res = rotateImage(img, angle, method)
    kept = res[res != 0]
    testthat::expect_equal(dim(res), dim(img))
    testthat::expect_length(kept, 16)
    testthat::expect_true(all(kept %in% img) && !anyDuplicated(kept))
  }
})


testthat::test_that("rotateImage() turns counter-clockwise and rotateFixed() clockwise", {

  img = random_image(6, 9, 5)
  arr = array(random_image(6, 27, 6), c(6, 9, 3))

  for (angle in c(90, 180, 270)) {

    testthat::expect_identical(rotateImage(img, angle, mode = 'full'), rotateFixed(img, 360 - angle))
    testthat::expect_identical(rotateImage(arr, angle, mode = 'full'), rotateFixed(arr, 360 - angle))
  }

  # a small angle turns in the same direction: the right end of a horizontal line moves up

  line = matrix(0, 21, 21)
  line[11, ] = 1
  res = rotateImage(line, 20)
  testthat::expect_lt(mean(which(res[, 19] == 1)), 11)
  testthat::expect_gt(mean(which(res[, 3] == 1)), 11)
})


testthat::test_that("rotateImage() equals a base R implementation, with 1 and with 3 threads", {

  for (size in sizes) for (angle in angles) for (mode in c('same', 'full')) {

    img = random_image(size[1], size[2], 7)
    dims = if (mode == 'same') size else full_size(size[1], size[2], angle)

    for (method in c('nearest', 'bilinear')) {

      ref = reference(img, angle, method, dims[1], dims[2])
      res = rotateImage(img, angle, method, mode, threads = 1)
      info = paste(c(size, angle, mode, method), collapse = ' ')

      testthat::expect_equal(dim(res), dims, info = info)
      if (identical(dim(res), dim(ref$values))) testthat::expect_equal(res[!ref$ties], ref$values[!ref$ties], tolerance = 1e-10, info = info)
      testthat::expect_identical(rotateImage(img, angle, method, mode, threads = 3), res, info = info)
    }
  }
})


testthat::test_that("the threads do not change the result of a bigger image", {

  img = random_image(210, 160, 8)
  arr = array(random_image(60, 240, 9), c(60, 80, 3))

  for (method in c('nearest', 'bilinear')) for (mode in c('same', 'full')) {

    testthat::expect_identical(rotateImage(img, 33, method, mode, threads = 4), rotateImage(img, 33, method, mode, threads = 1))
    testthat::expect_identical(rotateImage(arr, 33, method, mode, threads = 4), rotateImage(arr, 33, method, mode, threads = 1))
  }
})


testthat::test_that("bilinear reproduces a linear ramp and never leaves the range of the image", {

  ramp = outer(1:40, 1:40, function(i, j) i + 2 * j)

  for (angle in c(10, 30, 45, 120, 200, 333)) {

    a = angle * pi / 180
    y = row(ramp) - 20.5
    x = col(ramp) - 20.5
    i = y * cos(a) + x * sin(a) + 20.5
    j = x * cos(a) - y * sin(a) + 20.5
    inner = i >= 1 & i <= 40 & j >= 1 & j <= 40

    testthat::expect_equal(rotateImage(ramp, angle, 'bilinear')[inner], (i + 2 * j)[inner], tolerance = 1e-10)
  }

  for (size in sizes) for (angle in angles) {

    res = rotateImage(matrix(5, size[1], size[2]), angle, 'bilinear', 'full')
    testthat::expect_true(all(abs(res - 5) < 1e-12 | res == 0))

    # both methods fill the same output pixels

    testthat::expect_identical(res != 0, rotateImage(matrix(5, size[1], size[2]), angle, 'nearest', 'full') != 0)
  }
})


testthat::test_that("mode 'full' contains the whole image: more space around the image gives no more pixels", {

  for (size in c(sizes, list(c(10, 100), c(100, 10)))) for (angle in c(0, 90, 180, 270, angles)) {

    res = rotateImage(matrix(1, size[1], size[2]), angle, mode = 'full')

    # the same image in the middle of zeros; an even number of additional rows and columns keeps the centre

    pad = 2 * sum(size)
    big = matrix(0, size[1] + 2 * pad, size[2] + 2 * pad)
    big[pad + seq_len(size[1]), pad + seq_len(size[2])] = 1
    ref = reference(big, angle, 'nearest', nrow(res) + 20, ncol(res) + 20)

    testthat::expect_equal(dim(res), full_size(size[1], size[2], angle))
    if (!any(ref$ties & ref$values == 1)) testthat::expect_equal(sum(res), sum(ref$values))
    testthat::expect_gt(sum(res), 0)
  }

  testthat::expect_equal(sum(rotateImage(matrix(1, 10, 100), 90, mode = 'full')), 1000)
})


testthat::test_that("an array gives the same result as its 3 matrices, a data frame as its matrix", {

  arr = array(random_image(7, 36, 10), c(7, 12, 3))

  for (method in c('nearest', 'bilinear')) for (mode in c('same', 'full')) for (angle in c(0, 25, 90, 180, 270, 310)) {

    res = rotateImage(arr, angle, method, mode)
    for (i in 1:3) testthat::expect_identical(res[, , i], rotateImage(arr[, , i], angle, method, mode))
    testthat::expect_identical(rotateImage(as.data.frame(arr[, , 1]), angle, method, mode), rotateImage(unname(arr[, , 1]), angle, method, mode))
  }
})


testthat::test_that("missing and infinite pixels change only the output pixels that use them, and the input is not changed", {

  for (value in c(NA, NaN, Inf, -Inf)) {

    img = random_image(9, 9, 11)
    clean = img
    img[5, 5] = value
    copy = img + 0

    for (method in c('nearest', 'bilinear')) {

      for (angle in c(0, 90, 180, 270, 360)) testthat::expect_identical(rotateImage(img, angle, method), turn(img, angle / 90))

      res = rotateImage(img, 30, method)
      other = rotateImage(clean, 30, method)
      near = (row(img) - 5)^2 + (col(img) - 5)^2 <= 2

      testthat::expect_false(is.finite(res[5, 5]))
      testthat::expect_identical(res[!near], other[!near])
    }

    testthat::expect_identical(img, copy)
  }
})
