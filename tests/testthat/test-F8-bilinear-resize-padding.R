context("bilinear resize and padding")


# the maximum of the images is above 1.0, so that resizeImage() does not multiply them by 255

random_image = function(rows, columns, seed) {

  set.seed(seed)
  matrix(c(255, runif(rows * columns - 1, 0, 255)), rows, columns)
}

# base R reference: linear interpolation between the pixel centres with stats::approx(), first for the rows and then for
# the columns. Outside of the first and last centre the border pixel is used (rule = 2)

ref_lines = function(x, n_out) {

  n = nrow(x)
  at = (seq_len(n_out) - 0.5) * n / n_out + 0.5

  if (n == 1) return(x[rep(1, n_out), , drop = FALSE])

  matrix(apply(x, 2, function(y) approx(seq_len(n), y, xout = at, rule = 2)$y), n_out, ncol(x))
}

ref_bilinear = function(x, rows, columns) t(ref_lines(t(ref_lines(x, rows)), columns))

ref_padding = function(x, rows, columns, value) {

  up = (rows - nrow(x)) %/% 2
  left = (columns - ncol(x)) %/% 2

  out = matrix(value, rows, columns)
  out[up + seq_len(nrow(x)), left + seq_len(ncol(x))] = x

  list(data = out, padded_start = up, padded_end = rows - nrow(x) - up, padded_left = left, padded_right = columns - ncol(x) - left)
}

sizes = c(1, 2, 3, 4, 5, 7, 8, 13)


#----------------
# bilinear resize
#----------------

testthat::test_that("a bilinear resize equals the interpolation between the pixel centres with stats::approx()", {

  for (n_in in sizes) {

    for (n_out in c(sizes, 31)) {

      x = random_image(n_in, 6, n_in)

      testthat::expect_equal(resizeImage(x, n_out, 9, 'bilinear'), ref_bilinear(x, n_out, 9), tolerance = 1e-12)
      testthat::expect_equal(resizeImage(t(x), 4, n_out, 'bilinear'), ref_bilinear(t(x), 4, n_out), tolerance = 1e-12)
    }
  }
})


testthat::test_that("a bilinear resize of an array is the resize of each slice", {

  a = array(random_image(6, 15, 1), c(6, 5, 3))

  for (size in list(c(13, 11), c(3, 2), c(6, 5), c(1, 1))) {

    res = resizeImage(a, size[1], size[2], 'bilinear')

    testthat::expect_identical(dim(res), as.integer(c(size, 3)))

    for (i in 1:3) testthat::expect_equal(res[, , i], ref_bilinear(a[, , i], size[1], size[2])[, ], tolerance = 1e-12)
  }
})


testthat::test_that("a bilinear resize never leaves the range of the image", {

  for (n_in in sizes) {

    for (n_out in c(sizes, 80)) {

      x = random_image(n_in, n_in, n_in + n_out)
      res = resizeImage(x, n_out, n_out, 'bilinear')

      testthat::expect_true(min(res) >= min(x) && max(res) <= max(x))
      testthat::expect_identical(resizeImage(matrix(100.1, n_in, 3), n_out, 5, 'bilinear'), matrix(100.1, n_out, 5))
    }
  }

  testthat::expect_equal(resizeImage(matrix(10 * (1:4), 4, 4), 8, 4, 'bilinear')[, 1], c(10, 12.5, 17.5, 22.5, 27.5, 32.5, 37.5, 40))
})


testthat::test_that("the weights of a bilinear resize are between 0 and 1, sum to 1 and use at most 2 neighbouring pixels", {

  for (n_in in sizes) {

    for (n_out in c(sizes, 31)) {

      w = resizeImage(diag(255, n_in), n_out, n_in, 'bilinear') / 255        # row i has the weights of output row i

      testthat::expect_true(all(w >= 0 & w <= 1))
      testthat::expect_equal(rowSums(w), rep(1, n_out), tolerance = 1e-12)
      testthat::expect_true(all(apply(w > 0, 1, function(y) sum(y) <= 2 && diff(range(which(y))) <= 1)))
    }
  }
})


testthat::test_that("a bilinear resize to the same size returns the input, also next to missing and infinite pixels", {

  for (d in list(c(1, 1), c(1, 6), c(6, 1), c(2, 2), c(8, 5), c(49, 49))) {

    x = random_image(d[1], d[2], 3)
    testthat::expect_identical(resizeImage(x, d[1], d[2], 'bilinear'), x)
  }

  x = random_image(7, 6, 4)
  x[3, 3] = NaN
  x[5, 5] = Inf

  testthat::expect_identical(Augmentation(x, resiz_width = 7, resiz_height = 6, resiz_method = 'bilinear'), x)
})


testthat::test_that("a missing pixel changes only the output pixels that use it", {

  x = random_image(6, 6, 5)
  y = x
  y[3, 4] = NaN

  rows = ref_lines(diag(6), 12)[, 3] > 0
  columns = ref_lines(diag(6), 9)[, 4] > 0

  full = Augmentation(x, resiz_width = 12, resiz_height = 9, resiz_method = 'bilinear')
  res = Augmentation(y, resiz_width = 12, resiz_height = 9, resiz_method = 'bilinear')

  testthat::expect_identical(is.nan(res), outer(rows, columns, '&'))
  testthat::expect_identical(res[!is.nan(res)], full[!is.nan(res)])
})


testthat::test_that("an infinite pixel changes only the output pixels of resizeImage() that use it", {

  x = random_image(6, 6, 5)

  for (value in c(Inf, -Inf)) {

    y = x
    y[3, 4] = value

    for (size in list(c(12, 9), c(6, 6), c(4, 5), c(1, 1))) {

      uses_it = outer(ref_lines(diag(6), size[1])[, 3] > 0, ref_lines(diag(6), size[2])[, 4] > 0, '&')

      expected = resizeImage(x, size[1], size[2], 'bilinear')
      expected[uses_it] = value

      testthat::expect_identical(resizeImage(y, size[1], size[2], 'bilinear'), expected)

      res = resizeImage(array(y, c(6, 6, 3)), size[1], size[2], 'bilinear')
      testthat::expect_identical(as.vector(res), rep(as.vector(expected), 3))
    }
  }
})


testthat::test_that("a bilinear resize does not move the image: flipped and transposed images give the flipped and transposed result", {

  for (size in list(c(24, 14), c(4, 3), c(5, 9), c(12, 7), c(1, 1))) {

    x = random_image(12, 7, 6)
    res = resizeImage(x, size[1], size[2], 'bilinear')

    testthat::expect_equal(resizeImage(x[12:1, 7:1], size[1], size[2], 'bilinear'), res[size[1]:1, size[2]:1, drop = FALSE], tolerance = 1e-12)
    testthat::expect_equal(resizeImage(t(x), size[2], size[1], 'bilinear'), t(res), tolerance = 1e-12)
  }
})


testthat::test_that("a bilinear resize to half of the size is the mean of 2 x 2 pixels", {

  x = random_image(12, 8, 7)
  ref = (x[c(TRUE, FALSE), c(TRUE, FALSE)] + x[c(FALSE, TRUE), c(TRUE, FALSE)] + x[c(TRUE, FALSE), c(FALSE, TRUE)] + x[c(FALSE, TRUE), c(FALSE, TRUE)]) / 4

  testthat::expect_equal(resizeImage(x, 6, 4, 'bilinear'), ref, tolerance = 1e-12)
})


testthat::test_that("images with a maximum of at most 1.0 are multiplied by 255, as documented", {

  for (top in c(1 - 1e-12, 1, 1 + 1e-12)) {

    x = matrix(c(0, 0.25, 0.5, top), 2, 2)
    scale = if (top <= 1) 255 else 1

    testthat::expect_equal(resizeImage(x, 2, 2, 'bilinear'), x * scale, tolerance = 1e-14)
    testthat::expect_equal(resizeImage(x, 2, 2, 'bilinear', normalize_pixels = TRUE), x * scale / 255, tolerance = 1e-14)

    testthat::expect_equal(resizeImage(matrix(top, 3, 3), 2, 5, 'nearest'), matrix(top * scale, 2, 5), tolerance = 1e-14)
    testthat::expect_equal(resizeImage(matrix(top, 3, 3), 2, 5, 'nearest', normalize_pixels = TRUE), matrix(top * scale / 255, 2, 5), tolerance = 1e-14)
  }
})


testthat::test_that("an infinite or too big size of a bilinear resize is an error", {

  m = matrix(20 * (1:12), 3, 4)

  for (image in list(m, array(m, c(3, 4, 3)))) {

    for (size in c(Inf, 1e20, 2^64)) {

      testthat::expect_error(resizeImage(image, size, 3, 'bilinear'), 'between 1 and 2147483647')
      testthat::expect_error(resizeImage(image, 3, size, 'bilinear'), 'between 1 and 2147483647')
    }

    for (size in c(NA, -Inf, 0, 1 - 1e-9)) {

      testthat::expect_error(resizeImage(image, size, 3, 'bilinear'))
      testthat::expect_error(resizeImage(image, 3, size, 'bilinear'))
    }

    testthat::expect_identical(dim(resizeImage(image, 1, 3, 'bilinear'))[1:2], c(1L, 3L))
    testthat::expect_identical(dim(resizeImage(image, 3, 1, 'bilinear'))[1:2], c(3L, 1L))
    testthat::expect_identical(dim(resizeImage(image, 1e5, 1, 'bilinear'))[1:2], c(100000L, 1L))
  }
})


testthat::test_that("the first size above the limit of a bilinear resize is an error", {

  m = matrix(20 * (1:12), 3, 4)

  # without the check of the size this would allocate many GB, therefore it runs only if the check exists

  message_inf = tryCatch({ resizeImage(m, Inf, 3, 'bilinear'); '' }, error = function(e) conditionMessage(e))
  testthat::skip_if_not(grepl('between 1 and 2147483647', message_inf), 'the size is not checked')

  for (image in list(m, array(m, c(3, 4, 3)))) {

    testthat::expect_error(resizeImage(image, 2^31, 3, 'bilinear'), 'between 1 and 2147483647')
    testthat::expect_error(resizeImage(image, 3, 2^31, 'bilinear'), 'between 1 and 2147483647')
  }
})


testthat::test_that("the threads of hash_apply() give identical results with a bilinear resize", {

  set.seed(8)
  x = matrix(sample(0:255, 12 * 400, replace = TRUE) * 1.0, 12, 400)

  for (method in c('average_hash', 'dhash')) {

    utils::capture.output({
      one = hash_apply(x, 20, 20, hash_size = 8, method = method, mode = 'binary', threads = 1, resize = 'bilinear')
      several = hash_apply(x, 20, 20, hash_size = 8, method = method, mode = 'binary', threads = 3, resize = 'bilinear')
    })

    testthat::expect_identical(several, one)
  }
})


#--------
# padding
#--------

testthat::test_that("padding() puts the image at the same position as a base R implementation", {

  for (d in list(c(1, 1), c(1, 5), c(5, 1), c(4, 3))) {

    x = random_image(d[1], d[2], 9)
    x[1] = NA

    for (add_rows in 0:4) {

      for (add_cols in 0:4) {

        for (value in c(-1, NA, Inf)) {

          testthat::expect_equal(padding(x, d[1] + add_rows, d[2] + add_cols, value), ref_padding(x, d[1] + add_rows, d[2] + add_cols, value))
        }
      }
    }
  }

  a = array(random_image(6, 15, 10), c(6, 5, 3))
  res = padding(a, 9, 10, fill_value = 2)

  for (i in 1:3) testthat::expect_identical(res$data[, , i], ref_padding(a[, , i], 9, 10, 2)$data)

  testthat::expect_error(padding(a[, , 1], 5, 10), 'new_rows')
  testthat::expect_error(padding(a[, , 1], 9, 4), 'new_cols')
})


testthat::test_that("resizeImage() and padding() do not change their input", {

  x = random_image(6, 5, 11)
  keep = x + 0

  resizeImage(x, 6, 5, 'bilinear')
  resizeImage(x, 9, 3, 'bilinear')
  padding(x, 6, 5)
  padding(x, 9, 8)

  testthat::expect_identical(x, keep)

  int = matrix(1:30, 6, 5)
  testthat::expect_equal(resizeImage(int, 9, 3, 'bilinear'), ref_bilinear(int, 9, 3), tolerance = 1e-12)
  testthat::expect_identical(int, matrix(1:30, 6, 5))
})


#------
# speed
#------

# elapsed time relative to a base R operation on an image of the same size, the best of 3

best = function(fun) min(sapply(1:3, function(i) system.time(fun())[['elapsed']]))


testthat::test_that("a bilinear resize and padding() fill their result once", {

  testthat::skip_on_cran()

  x = random_image(1024, 1024, 12)

  base_r = best(function() for (i in 1:3) t(x) + 1)

  testthat::expect_lt(best(function() for (i in 1:3) resizeImage(x, 1024, 1024, 'bilinear')) / base_r, 10)
  testthat::expect_lt(best(function() for (i in 1:3) padding(x, 1126, 1126)) / base_r, 8)
})
