context("warpAffine(): transformation matrix, threads and holes")


# a transformation matrix from its 2 rows: x (column) and y (row) of the output, both counted from 0

affine = function(x, y) unname(rbind(x, y))

random_image = function(rows, columns, seed) {

  set.seed(seed)
  matrix(as.double(sample(1:255, rows * columns, replace = TRUE)), rows, columns)
}

rotation = function(degrees, x, y, scale = 1) {

  a = degrees * pi / 180
  A = scale * matrix(c(cos(a), sin(a), -sin(a), cos(a)), 2, 2)
  cbind(A, c(x, y) - A %*% c(x, y))
}

# base R implementation: the input position of every output pixel from solve(), then the nearest input pixel.
# 'ties' marks the output pixels that are (nearly) halfway between two input pixels or on the border of the image

reference = function(img, M, R, C) {

  target = expand.grid(y = seq_len(C) - 1, x = seq_len(R) - 1)
  p = solve(rbind(M, c(0, 0, 1)), rbind(target$x, target$y, 1))

  nearest = function(p, n) {

    inside = p > -0.5 & p < n
    idx = vapply(p, function(v) which.min(abs(seq_len(n) - 1 - v)), integer(1))
    idx[!inside] = NA
    half = abs(p - floor(p) - 0.5) < 1e-4 | abs(p - n) < 1e-4
    list(idx = idx, half = half)
  }

  column = nearest(p[1, ], ncol(img))
  row = nearest(p[2, ], nrow(img))

  values = img[cbind(row$idx, column$idx)]
  values[is.na(row$idx) | is.na(column$idx)] = 0

  list(values = matrix(values, C, R), ties = matrix(column$half | row$half, C, R))
}


testthat::test_that("an enlarged white image stays white", {

  white = matrix(255, 50, 40)

  for (k in c(1, 1.3, 2, 3, 4, 7.5)) {

    M = affine(c(k, 0, 0), c(0, k, 0))
    R = floor(k * 40)
    C = floor(k * 50)

    testthat::expect_identical(warpAffine(white, M, R, C), matrix(255, C, R))
    testthat::expect_identical(warpAffine(array(255, c(50, 40, 3)), M, R, C), array(255, c(C, R, 3)))
  }
})


testthat::test_that("an image enlarged 2 times repeats every pixel", {

  for (size in list(c(1, 1), c(1, 6), c(6, 1), c(9, 14))) {

    img = random_image(size[1], size[2], 1)
    res = warpAffine(img, affine(c(2, 0, 0), c(0, 2, 0)), 2 * size[2], 2 * size[1])
    testthat::expect_identical(res, kronecker(img, matrix(1, 2, 2)))
  }
})


testthat::test_that("a rotated white image has no holes", {

  for (degrees in c(1, 30, 45, 60, 135)) {

    M = rotation(degrees, 49.5, 49.5)
    res = warpAffine(matrix(1, 100, 100), M, 100, 100)

    # every pixel inside the circle with a radius of 49 pixels comes from the image

    inside = outer(0:99, 0:99, function(y, x) (x - 49.5)^2 + (y - 49.5)^2 < 49^2)
    testthat::expect_true(all(res[inside] == 1))
  }
})


testthat::test_that("the identity, shifts, flips and quarter turns move every pixel exactly", {

  img = random_image(7, 11, 2)
  h = nrow(img)
  w = ncol(img)

  testthat::expect_identical(warpAffine(img, affine(c(1, 0, 0), c(0, 1, 0)), w, h), img)
  testthat::expect_identical(warpAffine(img, affine(c(-1, 0, w - 1), c(0, 1, 0)), w, h), img[, w:1])
  testthat::expect_identical(warpAffine(img, affine(c(1, 0, 0), c(0, -1, h - 1)), w, h), img[h:1, ])
  testthat::expect_identical(warpAffine(img, affine(c(0, 1, 0), c(1, 0, 0)), h, w), t(img))
  testthat::expect_identical(warpAffine(img, affine(c(0, -1, h - 1), c(1, 0, 0)), h, w), t(img[h:1, ]))

  # the same turn with the rounding errors of cos() and sin()

  a = pi / 2
  testthat::expect_identical(warpAffine(img, affine(c(cos(a), -sin(a), h - 1), c(sin(a), cos(a), 0)), h, w), t(img[h:1, ]))

  shifted = matrix(0, h, w)
  shifted[3:h, 4:w] = img[1:(h - 2), 1:(w - 3)]
  testthat::expect_identical(warpAffine(img, affine(c(1, 0, 3), c(0, 1, 2)), w, h), shifted)

  shifted = matrix(0, h, w)
  shifted[1:(h - 2), 1:(w - 3)] = img[3:h, 4:w]
  testthat::expect_identical(warpAffine(img, affine(c(1, 0, -3), c(0, 1, -2)), w, h), shifted)

  # nothing of the image is in the output

  for (shift in c(-w, w, 1e6, -1e6, 1e300)) testthat::expect_identical(warpAffine(img, affine(c(1, 0, shift), c(0, 1, 0)), w, h), matrix(0, h, w))
})


testthat::test_that("an image reduced 2 times keeps the pixels that are mapped exactly to an output pixel", {

  img = random_image(20, 31, 3)
  res = warpAffine(img, affine(c(0.5, 0, 0), c(0, 0.5, 0)), 16, 10)
  testthat::expect_identical(res, img[seq(1, 20, 2), seq(1, 31, 2)])
})


testthat::test_that("a shift by a part of a pixel is rounded: below, at and above one half", {

  img = matrix(as.double(1:5), 1, 5)
  shift = function(s) as.vector(warpAffine(img, affine(c(1, 0, s), c(0, 1, 0)), 7, 1))

  moved_0 = c(1:5, 0, 0)
  moved_1 = c(0, 1:5, 0)

  for (s in c(0, 1e-14, -1e-14)) testthat::expect_equal(shift(s), moved_0)

  # right border: the output pixel at the position 5 has the input position 5 - s, which is still below the image width

  testthat::expect_equal(shift(0.4), c(1:5, 5, 0))
  testthat::expect_equal(shift(0.6), moved_1)

  # halfway between two pixels: the first one, also with a rounding error

  for (s in c(0.5, 0.5 - 1e-12, 0.5 + 1e-12)) testthat::expect_equal(shift(s), moved_1)

  # left border: the input position of the output pixel 0 is -s

  testthat::expect_equal(shift(0.49)[1], 1)
  testthat::expect_equal(shift(0.51)[1], 0)
  testthat::expect_equal(shift(1), moved_1)
})


testthat::test_that("warpAffine() equals a base R implementation, for a matrix and an array, with 1 and with 3 threads", {

  set.seed(4)

  matrices = c(list(rotation(30, 10, 8), rotation(-75, 10, 8, 1.7), rotation(200, 10, 8, 0.4), affine(c(0.3, -0.2, 6.1), c(0.1, 0.3, 0.2))),
               lapply(1:12, function(i) cbind(matrix(runif(4, -2, 2), 2, 2), runif(2, -5, 20))))

  for (size in list(c(17, 23), c(1, 23), c(17, 1), c(1, 1))) {

    img = random_image(size[1], size[2], 5)
    img[1] = NA
    img[length(img)] = Inf
    arr = array(c(img, rev(img), img * 2), c(size, 3))

    for (M in matrices) {

      expected = reference(img, M, 25, 19)
      ok = !expected$ties
      res = warpAffine(img, M, 25, 19)

      testthat::expect_identical(dim(res), c(19L, 25L))
      testthat::expect_gt(mean(ok), 0.9)
      testthat::expect_equal(res[ok], expected$values[ok])

      testthat::expect_identical(warpAffine(img, M, 25, 19, threads = 3), res)

      res_3d = warpAffine(arr, M, 25, 19)
      for (i in 1:3) testthat::expect_identical(res_3d[, , i], warpAffine(matrix(arr[, , i], size[1], size[2]), M, 25, 19))
    }
  }
})


testthat::test_that("the result does not depend on the number of threads", {

  img = random_image(600, 600, 6)

  for (M in list(affine(c(0.05, 0, 0), c(0, 0.05, 0)), affine(c(0.3, -0.2, 60), c(0.1, 0.3, 0)), rotation(30, 300, 300, 2))) {

    one = warpAffine(img, M, 200, 200, threads = 1)
    for (i in 1:3) for (threads in 2:3) testthat::expect_identical(warpAffine(img, M, 200, 200, threads = threads), one)
  }
})


testthat::test_that("the input image and the transformation matrix are not changed", {

  img = random_image(6, 8, 7)
  M = rotation(30, 4, 3)
  copies = list(img + 0, M + 0)

  warpAffine(img, M, 8, 6)
  testthat::expect_identical(list(img, M), copies)
})


testthat::test_that("R, C and threads have to be at least 1", {

  img = random_image(5, 5, 8)
  M = affine(c(1, 0, 0), c(0, 1, 0))

  testthat::expect_identical(warpAffine(img, M, 1, 1), img[1, 1, drop = FALSE])

  for (wrong in list(0, -1, 0.5, NA, NaN, Inf, "a", NULL, 1:2)) {

    testthat::expect_error(warpAffine(img, M, wrong, 5), "'R'")
    testthat::expect_error(warpAffine(img, M, 5, wrong), "'C'")
    testthat::expect_error(warpAffine(img, M, 5, 5, threads = wrong), "'threads'")
  }
})


testthat::test_that("a transformation matrix without an inverse is an error", {

  img = random_image(5, 5, 9)
  arr = array(img, c(5, 5, 3))

  singular = list(matrix(0, 2, 3),
                  affine(c(0, 0, 5), c(0, 0, 5)),
                  affine(c(1, 2, 0), c(2, 4, 0)),
                  affine(c(0.1, 0.3, 0), c(0.2, 0.6, 0)),
                  affine(c(1, 1, 0), c(1, 1 + 1e-13, 0)),
                  affine(c(1e-200, 0, 0), c(0, 1e-200, 0)))

  for (M in singular) {

    testthat::expect_error(warpAffine(img, M, 5, 5), "inverse")
    testthat::expect_error(warpAffine(arr, M, 5, 5), "inverse")
  }

  # a small scale or a strong shear has an inverse

  for (M in list(affine(c(1e-6, 0, 0), c(0, 1e-6, 0)), affine(c(1, 1, 0), c(1, 1 + 1e-9, 0)))) {

    testthat::expect_identical(warpAffine(img, M, 5, 5)[1, 1], img[1, 1])
  }
})


# the last test, because a wrong size of M ended the R session

testthat::test_that("the transformation matrix has to be a numeric 2 x 3 matrix with finite values", {

  img = random_image(5, 5, 10)
  arr = array(img, c(5, 5, 3))

  wrong = list(diag(4), diag(2), diag(3), matrix(1, 3, 2), matrix(1, 2, 4), matrix(0, 0, 0), c(1, 0, 0, 1, 0, 0), NULL, matrix('1', 2, 3))

  for (value in c(NA, NaN, Inf, -Inf)) {

    wrong = c(wrong, list(affine(c(value, 0, 0), c(0, 1, 0)), affine(c(1, 0, 0), c(0, 1, value))))
  }

  for (M in wrong) for (threads in 1:2) {

    testthat::expect_error(warpAffine(img, M, 5, 5, threads = threads), "'M'")
    testthat::expect_error(warpAffine(arr, M, 5, 5, threads = threads), "'M'")
  }

  # the C++ code does not rely on the checks of the R function

  for (M in list(diag(4), affine(c(NaN, 0, 0), c(0, 1, 0)))) {

    testthat::expect_error(warpAffine_2d(img, M, 5, 5, 2), "'M'")
    testthat::expect_error(warp_affine_3d(arr, M, 5, 5), "'M'")
  }

  # an integer matrix is fine

  testthat::expect_identical(warpAffine(img, matrix(c(1L, 0L, 0L, 1L, 0L, 0L), 2, 3), 5, 5), img)
})
