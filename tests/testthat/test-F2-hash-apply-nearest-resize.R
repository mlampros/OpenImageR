context("hash_apply() and the nearest resize")


# References in base R, independent of the C++ code
#--------------------------------------------------

# 1-based index of the input pixel that contains the centre of every output pixel

ref_index = function(n_in, n_out) ((2 * (seq_len(n_out) - 1) + 1) * n_in) %/% (2 * n_out) + 1

ref_resize = function(m, w, h) m[ref_index(nrow(m), w), ref_index(ncol(m), h), drop = FALSE]

ref_dct = function(n) outer(0:(n - 1), 0:(n - 1), function(k, i) cos(pi / n * (i + 0.5) * k))

ref_bits = function(m, method, hash_size, highfreq_factor) {

  if (method == 'average_hash') {
    r = ref_resize(m, hash_size, hash_size)
    b = r > mean(r)
  }
  if (method == 'dhash') {
    r = ref_resize(m, hash_size, hash_size + 1)
    b = r[, -1, drop = FALSE] > r[, -ncol(r), drop = FALSE]
  }
  if (method == 'phash') {
    n = hash_size * highfreq_factor
    D = ref_dct(n)
    low = (D %*% ref_resize(m, n, n) %*% t(D))[seq_len(hash_size), seq_len(hash_size), drop = FALSE]
    b = low > median(low)
  }
  as.numeric(t(b))                                         # row by row
}

# packBits() puts the first bit in the lowest position of each byte, as the hash strings do

ref_hex = function(bits) {

  bits = c(bits, rep(0, (8 - length(bits) %% 8) %% 8))
  paste(as.character(packBits(as.raw(bits))), collapse = '')
}

quiet = function(...) {

  utils::capture.output(res <- hash_apply(...))
  res
}

# 'n' images with rows * columns pixels, one image per row

make_images = function(n, rows, columns, seed = 1) {

  set.seed(seed)
  matrix(as.double(sample(0:255, n * rows * columns, replace = TRUE)), n)
}


# nearest resize
#---------------

testthat::test_that("a nearest resize to the same size returns the input", {

  set.seed(1)

  for (d in list(c(6, 6), c(2, 7), c(49, 31), c(1, 5), c(5, 1), c(1, 1))) {

    m = matrix(sample(2:255, prod(d), replace = TRUE) + 0.5, d[1], d[2])

    testthat::expect_identical(resizeImage(m, d[1], d[2]), m)
  }

  a = array(sample(2:255, 8 * 5 * 3, replace = TRUE) + 0.5, c(8, 5, 3))

  testthat::expect_identical(resizeImage(a, 8, 5), a)
})


testthat::test_that("Augmentation() without a transformation returns the input", {

  m = matrix(as.double(1:36) * 7, 6, 6)

  testthat::expect_equal(Augmentation(m), m)
})


testthat::test_that("a nearest resize to a multiple of the size repeats every pixel", {

  m = matrix(as.double(1:12) * 10, 4, 3)

  for (k in 1:4) {

    testthat::expect_identical(resizeImage(m, 4 * k, 3 * k), m[rep(1:4, each = k), rep(1:3, each = k)])
  }
})


testthat::test_that("a nearest resize takes the pixel with the nearest centre, for every size", {

  for (n_in in c(1, 2, 3, 7, 8, 49, 50)) {

    m = matrix(as.double(seq_len(n_in)) + 1, n_in, 2)

    for (n_out in unique(c(1:20, max(1, n_in - 1), n_in, n_in + 1, 2 * n_in))) {

      idx = resizeImage(m, n_out, 2)[, 1] - 1

      dist_to_centre = abs(outer((seq_len(n_out) - 0.5) * n_in / n_out, seq_len(n_in) - 0.5, '-'))

      testthat::expect_equal(dist_to_centre[cbind(seq_len(n_out), idx)], apply(dist_to_centre, 1, min))
      testthat::expect_identical(idx, as.double(ref_index(n_in, n_out)))
    }
  }
})


testthat::test_that("a nearest resize gives no warning for any size", {

  for (n_in in 2:200) {

    m = matrix(2, n_in, n_in)

    for (n_out in c(8, 16, 24, 32)) {

      testthat::expect_silent(res <- resizeImage(m, n_out, n_out))
      testthat::expect_identical(dim(res), as.integer(c(n_out, n_out)))
    }
  }
})


testthat::test_that("an infinite or too big size of a nearest resize is an error", {

  m = matrix(20 * (1:12), 3, 4)

  for (image in list(m, array(m, c(3, 4, 3)))) {

    for (size in c(Inf, 1e20, 2^64, 2^31)) {

      testthat::expect_error(resizeImage(image, size, 3, 'nearest'), 'between 1 and 2147483647')
      testthat::expect_error(resizeImage(image, 3, size, 'nearest'), 'between 1 and 2147483647')
    }

    for (size in c(NA, -Inf, 0, 1 - 1e-9)) {

      testthat::expect_error(resizeImage(image, size, 3, 'nearest'))
      testthat::expect_error(resizeImage(image, 3, size, 'nearest'))
    }

    testthat::expect_identical(dim(resizeImage(image, 1, 3, 'nearest'))[1:2], c(1L, 3L))
    testthat::expect_identical(dim(resizeImage(image, 3, 1, 'nearest'))[1:2], c(3L, 1L))
    testthat::expect_identical(dim(resizeImage(image, 1e5, 1, 'nearest'))[1:2], c(100000L, 1L))
  }
})


# hash strings
#-------------

testthat::test_that("the hash string holds all bits of the hash", {

  set.seed(2)

  m = matrix(runif(64 * 64) * 255, 64, 64)

  for (h in 1:10) {

    n_char = 2 * ceiling(h^2 / 8)

    for (f in list(function(mode) average_hash(m, h, mode), function(mode) dhash(m, h, mode), function(mode) phash(m, h, 4, mode))) {

      testthat::expect_identical(nchar(f('hash')), as.integer(n_char))
      testthat::expect_identical(f('hash'), ref_hex(as.vector(f('binary'))))
    }
  }
})


testthat::test_that("the last group of bits is written below, at and above a multiple of 8", {

  for (n in c(1, 7, 8, 9, 15, 16, 17, 63, 64, 65)) {

    for (bits in list(rep(1, n), rep(0, n), c(rep(0, n - 1), 1), rep(c(1, 0), length.out = n))) {

      testthat::expect_identical(binary_to_hex(matrix(bits, 1)), ref_hex(bits))
    }
  }
})


# size checks
#------------

testthat::test_that("hash_size is compared with the size of the images and not with their number", {

  for (mode in c('binary', 'hash')) {

    for (n in c(1, 5, 40)) {

      x = make_images(n, 12, 14)
      n_hashes = function(res) if (mode == 'binary') nrow(res) else length(res)

      testthat::expect_equal(n_hashes(quiet(x, 12, 14, hash_size = 11, method = 'average_hash', mode = mode)), n)
      testthat::expect_error(quiet(x, 12, 14, hash_size = 12, method = 'average_hash', mode = mode), 'hash size should be less')
      testthat::expect_error(quiet(x, 12, 14, hash_size = 13, method = 'average_hash', mode = mode), 'hash size should be less')

      testthat::expect_equal(n_hashes(quiet(x, 12, 14, hash_size = 10, method = 'dhash', mode = mode)), n)
      testthat::expect_error(quiet(x, 12, 14, hash_size = 11, method = 'dhash', mode = mode), 'hash size should be less')
      testthat::expect_error(quiet(x, 12, 14, hash_size = 12, method = 'dhash', mode = mode), 'hash size should be less')

      testthat::expect_equal(n_hashes(quiet(x, 12, 14, hash_size = 4, highfreq_factor = 3, method = 'phash', mode = mode)), n)
      testthat::expect_error(quiet(x, 12, 14, hash_size = 13, highfreq_factor = 1, method = 'phash', mode = mode), 'hash_size')
    }
  }
})


testthat::test_that("rows times columns has to be equal to the number of pixels", {

  x = make_images(30, 28, 28)

  for (mode in c('binary', 'hash')) {

    for (method in c('average_hash', 'dhash', 'phash')) {

      testthat::expect_error(quiet(x, 28, 27, method = method, mode = mode), 'should be equal to the columns')
      testthat::expect_error(quiet(x, 20, 20, hash_size = 4, method = method, mode = mode), 'should be equal to the columns')
      testthat::expect_error(quiet(x, 28, 29, method = method, mode = mode), 'should be equal to the columns')
      testthat::expect_error(quiet(x, -28, -28, method = method, mode = mode), 'should be equal to the columns')
      testthat::expect_silent(quiet(x, 28, 28, method = method, mode = mode))
      testthat::expect_silent(quiet(x, 14, 56, hash_size = 4, method = method, mode = mode))
    }
  }
})


# hash_apply() against base R, 1 thread against 2
#------------------------------------------------

testthat::test_that("hash_apply() equals a base R implementation, with 1 and with 2 threads", {

  rows = 49
  columns = 52
  n = 6

  x = make_images(n, rows, columns)
  x[2, ] = rep(c(0, 255), length.out = ncol(x))            # ties
  x[3, ] = x[1, ]                                          # duplicate

  arr = array(0, c(rows, columns, n))
  for (i in seq_len(n)) arr[, , i] = matrix(x[i, ], rows, columns)

  grid = rbind(data.frame(method = 'average_hash', hash_size = c(1, 2, 3, 8, 48), hf = 1),
               data.frame(method = 'dhash', hash_size = c(1, 2, 3, 8, 47), hf = 1),
               data.frame(method = 'phash', hash_size = c(2, 3, 8, 8), hf = c(4, 4, 4, 6)))

  for (g in seq_len(nrow(grid))) {

    method = grid$method[g]; h = grid$hash_size[g]; hf = grid$hf[g]

    ref = matrix(unlist(lapply(seq_len(n), function(i) ref_bits(arr[, , i], method, h, hf))), n, byrow = TRUE)

    for (threads in 1:2) {

      res_m = quiet(x, rows, columns, h, hf, method, 'binary', threads)
      res_a = quiet(arr, rows, columns, h, hf, method, 'binary', threads)

      keep = if (method == 'phash') -2 else seq_len(n)     # the DCT of the periodic image has coefficients of about 0, where rounding decides

      testthat::expect_equal(res_m[keep, ], ref[keep, ])
      testthat::expect_equal(res_a[keep, ], ref[keep, ])
      testthat::expect_identical(quiet(x, rows, columns, h, hf, method, 'hash', threads), apply(res_m, 1, ref_hex))
      testthat::expect_identical(quiet(arr, rows, columns, h, hf, method, 'hash', threads), apply(res_a, 1, ref_hex))
    }
  }
})


testthat::test_that("the result does not depend on the number of threads", {

  x = make_images(60, 49, 49, seed = 3)
  arr = array(t(x), c(49, 49, 60))

  for (obj in list(x, arr)) {

    for (resize in c('nearest', 'bilinear')) {

      for (method in c('average_hash', 'dhash', 'phash')) {

        for (mode in c('binary', 'hash')) {

          one = quiet(obj, 49, 49, 8, 4, method, mode, 1, resize)

          testthat::expect_identical(quiet(obj, 49, 49, 8, 4, method, mode, 2, resize), one)
        }
      }
    }
  }
})


testthat::test_that("mode = 'hash' uses the threads as mode = 'binary' does", {

  testthat::skip_on_cran()
  testthat::skip_if(isTRUE(parallel::detectCores() < 4), "needs 4 cores")

  # average_hash: its time does not depend on the speed of the DCT of phash

  x = make_images(1000, 64, 64, seed = 4)

  times = function(mode, threads) {

    s = system.time(quiet(x, 64, 64, 8, 4, 'average_hash', mode, threads))
    c(elapsed = s[['elapsed']], cpu = s[['user.self']] + s[['sys.self']])
  }

  # the four cases in turns, so that other work on the machine slows all of them down; the best of 5 of each

  runs = replicate(5, rbind(binary_1 = times('binary', 1), binary_4 = times('binary', 4),
                            hash_1 = times('hash', 1), hash_4 = times('hash', 4)), simplify = FALSE)
  best = Reduce(pmin, runs)

  # both skips are decided from the reference case (mode = 'binary') only

  testthat::skip_if(best['binary_1', 'elapsed'] > 1.5 * best['binary_1', 'cpu'], 'the machine is too busy')

  gain_binary = 1 - best['binary_4', 'elapsed'] / best['binary_1', 'elapsed']
  testthat::skip_if(gain_binary < 0.4, 'the machine is too busy to show an effect of the threads')

  # the former code hashed the images one after the other in mode = 'hash': no gain at all

  gain_hash = 1 - best['hash_4', 'elapsed'] / best['hash_1', 'elapsed']
  testthat::expect_gt(gain_hash, gain_binary / 2)
})


# The next tests are the last ones, because the former code ended the R session here
#-----------------------------------------------------------------------------------

testthat::test_that("a hash_size or a highfreq_factor below 1 is an error", {

  x = make_images(10, 28, 28)
  arr = array(t(x), c(28, 28, 10))

  for (obj in list(x, arr)) {

    for (mode in c('binary', 'hash')) {

      for (method in c('average_hash', 'dhash', 'phash')) {

        for (h in c(0, -1, NA)) {

          testthat::expect_error(quiet(obj, 28, 28, hash_size = h, method = method, mode = mode), 'hash_size')
        }
      }

      testthat::expect_error(quiet(obj, 28, 28, highfreq_factor = 0, method = 'phash', mode = mode), 'highfreq_factor')
      testthat::expect_error(quiet(obj, 28, 28, hash_size = 65536, highfreq_factor = 65536, method = 'phash', mode = mode), 'hash_size')
    }
  }
})


testthat::test_that("an image that can not be hashed is an error of R, with 1 and with 2 threads", {

  x = make_images(10, 28, 28)
  x[4, ] = NaN
  x[7, ] = NA
  x[9, 1] = Inf
  arr = array(t(x), c(28, 28, 10))

  for (obj in list(x, arr)) {

    for (mode in c('binary', 'hash')) {

      for (threads in 1:2) {

        testthat::expect_error(quiet(obj, 28, 28, method = 'phash', mode = mode, threads = threads), 'image 4 ')
        testthat::expect_silent(quiet(obj, 28, 28, method = 'average_hash', mode = mode, threads = threads))
        testthat::expect_silent(quiet(obj, 28, 28, method = 'dhash', mode = mode, threads = threads))
      }
    }
  }
})


testthat::test_that("hash_apply() with more than one thread does not call R from the threads", {

  x = make_images(300, 49, 49, seed = 5)

  one = quiet(x, 49, 49, 8, 4, threads = 1)

  for (i in 1:5) testthat::expect_identical(quiet(x, 49, 49, 8, 4, threads = 4), one)
})
