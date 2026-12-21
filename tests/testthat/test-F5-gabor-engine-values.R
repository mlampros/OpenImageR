context("Gabor features: size of the images, local energy, downsampled magnitude, speed")


gabor = GaborFeatureExtract$new()

random_image = function(rows, columns) matrix(as.double(sample(0:255, rows * columns, replace = TRUE)), rows, columns)

as_rows = function(images) matrix(unlist(images), nrow = length(images), byrow = TRUE)

every = function(n, by) seq(1, n, by = by)


# base R implementation
#----------------------

# Gabor filter: a Gaussian times a complex wave  [ Haghighat et al. 2015, https://github.com/mhaghighat/gabor ]

ref_filter = function(scale, orientation, orientations, rows, columns) {

  f = 0.25 / sqrt(2)^(scale - 1)
  theta = (orientation - 1) / orientations * pi
  x = matrix(seq_len(rows) - (rows + 1) / 2, rows, columns)
  y = matrix(seq_len(columns) - (columns + 1) / 2, rows, columns, byrow = TRUE)
  xp = x * cos(theta) + y * sin(theta)
  yp = -x * sin(theta) + y * cos(theta)
  f^2 / (2 * pi) * exp(-f^2 / 2 * (xp^2 + yp^2)) * exp(2i * pi * f * xp)
}

# convolution of the size of the image: sum of the shifted images (0 outside) times the weights of the filter

ref_convolve = function(img, filter) {

  n = nrow(img); m = ncol(img); a = nrow(filter); b = ncol(filter)
  padded = matrix(0, n + 2 * a, m + 2 * b)
  padded[a + seq_len(n), b + seq_len(m)] = img
  out = matrix(0i, n, m)
  for (p in seq_len(a)) for (q in seq_len(b)) {
    out = out + filter[p, q] * padded[a + seq_len(n) + a %/% 2 - p + 1, b + seq_len(m) + b %/% 2 - q + 1]
  }
  out
}

ref_features = function(img, scales, orientations, rows, columns, by_row = 1, by_col = 1, normalize = FALSE) {

  energy = amplitude = magnitude = NULL

  for (s in seq_len(scales)) {

    magn = 0
    for (o in seq_len(orientations)) {

      res = ref_convolve(img, ref_filter(s, o, orientations, rows, columns))[every(nrow(img), by_row), every(ncol(img), by_col), drop = FALSE]
      magn = magn + Mod(res) / orientations
      re = as.vector(Re(res))
      if (normalize) re = (re - mean(re)) / sqrt(mean((re - mean(re))^2))
      energy = c(energy, sum(re^2))
      amplitude = c(amplitude, sum(abs(re)))
    }
    magnitude = c(magnitude, as.vector(magn))
  }

  list(magnitude = magnitude, energy_aptitude = c(energy, amplitude))
}


testthat::test_that("gabor_feature_engine() equals a base R implementation, with 1 and with 3 threads", {

  set.seed(1)

  # rows and columns of the image, scales, orientations, rows and columns of the filter

  cases = list(c(11, 14, 2, 3, 5, 5), c(14, 11, 1, 1, 7, 3), c(9, 9, 3, 4, 1, 1), c(6, 8, 2, 2, 4, 6),           # an even filter
               c(5, 4, 2, 2, 9, 11), c(1, 9, 2, 3, 3, 3), c(9, 1, 2, 3, 3, 3), c(1, 1, 2, 3, 5, 5))              # a filter that is larger than the image, a single row, column or pixel

  for (x in cases) {

    images = lapply(1:7, function(i) random_image(x[1], x[2]))
    images[[3]] = images[[2]]                                                                                    # duplicated, blank and constant image
    images[[4]][] = 0
    images[[5]][] = 7

    expected = lapply(images, ref_features, x[3], x[4], x[5], x[6])

    one = gabor$gabor_feature_engine(as_rows(images), x[1], x[2], x[3], x[4], x[5], x[6], threads = 1)
    three = gabor$gabor_feature_engine(as_rows(images), x[1], x[2], x[3], x[4], x[5], x[6], threads = 3)

    testthat::expect_identical(three, one)
    testthat::expect_equal(one$energy_aptitude, do.call(rbind, lapply(expected, `[[`, 'energy_aptitude')))
    testthat::expect_equal(one$magnitude, do.call(rbind, lapply(expected, `[[`, 'magnitude')))
  }
})


testthat::test_that("gabor_feature_engine() returns the local energy and the amplitude of gabor_feature_extraction()", {

  set.seed(2)
  images = lapply(1:3, function(i) random_image(20, 17))

  for (normalize in c(FALSE, TRUE)) for (by in list(NULL, c(2, 3))) {

    engine = gabor$gabor_feature_engine(as_rows(images), 20, 17, 2, 3, 5, 5, downsample_gabor = !is.null(by), downsample_rows = by[1], downsample_cols = by[2],
                                        normalize_features = normalize)

    for (i in 1:3) {

      one = gabor$gabor_feature_extraction(images[[i]], 2, 3, 5, 5, downsample_gabor = !is.null(by), downsample_rows = by[1], downsample_cols = by[2],
                                           normalize_features = normalize)$gaborFeatures

      testthat::expect_equal(engine$energy_aptitude[i, , drop = FALSE], one$energy_aptitude)
      testthat::expect_equal(engine$magnitude[i, , drop = FALSE], one$magnitude)
    }
  }
})


testthat::test_that("the downsampled magnitude is every n-th row and column of the magnitude", {

  set.seed(3)
  img = random_image(20, 24)
  full = gabor$gabor_feature_extraction(img, 2, 4, 7, 7, vectorize_magnitude = FALSE)$gaborFeatures$magnitude

  # factors below, at and above the size of the image

  for (by in list(c(1, 1), c(2, 3), c(3, 1), c(1, 5), c(19, 23), c(20, 24), c(21, 25), c(2.9, 3.9))) {

    for (threads in c(1, 3)) {

      f = function(vectorize) gabor$gabor_feature_extraction(img, 2, 4, 7, 7, downsample_gabor = TRUE, downsample_rows = by[1], downsample_cols = by[2],
                                                             threads = threads, vectorize_magnitude = vectorize)$gaborFeatures$magnitude

      expected = lapply(full, function(m) m[every(20, floor(by[1])), every(24, floor(by[2])), drop = FALSE])

      testthat::expect_equal(f(FALSE), expected)
      testthat::expect_equal(f(TRUE), matrix(unlist(expected), 1))
    }
  }
})


testthat::test_that("gabor_feature_engine() with downsampling equals a base R implementation and returns only the downsampled magnitude", {

  set.seed(4)
  images = lapply(1:4, function(i) random_image(10, 13))

  for (by in list(c(1, 1), c(2, 3), c(9, 12), c(10, 13), c(11, 14))) for (normalize in c(FALSE, TRUE)) {

    if (normalize && by[1] > 3) next                                                                             # a single value or a few equal values have no variance

    expected = lapply(images, ref_features, 2, 3, 5, 3, by[1], by[2], normalize)

    f = function(threads) gabor$gabor_feature_engine(as_rows(images), 10, 13, 2, 3, 5, 3, downsample_gabor = TRUE, downsample_rows = by[1], downsample_cols = by[2],
                                                     normalize_features = normalize, threads = threads)
    res = f(1)

    testthat::expect_identical(f(3), res)
    testthat::expect_equal(dim(res$magnitude), c(4, 2 * ceiling(10 / by[1]) * ceiling(13 / by[2])))
    testthat::expect_equal(res$magnitude, do.call(rbind, lapply(expected, `[[`, 'magnitude')))
    testthat::expect_equal(res$energy_aptitude, do.call(rbind, lapply(expected, `[[`, 'energy_aptitude')))
  }
})


testthat::test_that("a missing or infinite pixel gives missing values next to it and does not change the other images", {

  set.seed(5)
  images = lapply(1:4, function(i) random_image(12, 15))
  good = gabor$gabor_feature_engine(as_rows(images), 12, 15, 2, 4, 5, 3)

  near = matrix(FALSE, 12, 15)
  near[4:8, 8:10] = TRUE

  for (value in c(NA, NaN, Inf, -Inf)) for (threads in c(1, 3)) {

    x = images
    x[[2]][6, 9] = value
    res = gabor$gabor_feature_engine(as_rows(x), 12, 15, 2, 4, 5, 3, threads = threads)

    testthat::expect_identical(is.na(res$magnitude[2, ]), rep(as.vector(near), 2))
    testthat::expect_identical(res$magnitude[2, !near], good$magnitude[2, !near])
    testthat::expect_true(all(is.na(res$energy_aptitude[2, ])))
    testthat::expect_identical(lapply(res, function(m) m[-2, ]), lapply(good, function(m) m[-2, ]))
  }
})


testthat::test_that("gabor_feature_engine() accepts a data frame, an integer matrix and a matrix without rows", {

  set.seed(6)
  x = as_rows(lapply(1:3, function(i) random_image(6, 7)))
  expected = gabor$gabor_feature_engine(x, 6, 7, 2, 2, 3, 3)
  before = x + 0

  testthat::expect_identical(gabor$gabor_feature_engine(as.data.frame(x), 6, 7, 2, 2, 3, 3), expected)
  testthat::expect_identical(gabor$gabor_feature_engine(matrix(as.integer(x), 3), 6, 7, 2, 2, 3, 3), expected)
  testthat::expect_identical(x, before)
  testthat::expect_equal(lapply(gabor$gabor_feature_engine(x[0, ], 6, 7, 2, 2, 3, 3), dim), list(magnitude = c(0, 84), energy_aptitude = c(0, 8)))

  for (wrong in list(data.frame(a = 'a', b = 'b'), matrix('a', 1, 2), c(1, 2), NULL, array(1, c(1, 2, 1)))) {
    testthat::expect_error(gabor$gabor_feature_engine(wrong, 1, 2, 1, 1, 1, 1), 'img_data')
  }
})


testthat::test_that("the downsampling factors have to be at least 1", {

  set.seed(7)
  img = random_image(6, 7)

  for (wrong in list(0.99, 0, -1, NA, NaN, Inf, 3e9, 'a', 1:2)) for (which_one in 1:2) {

    by = list(2, 2)
    by[[which_one]] = wrong
    message = c('downsample_rows', 'downsample_cols')[which_one]

    testthat::expect_error(gabor$gabor_feature_extraction(img, 2, 2, 3, 3, downsample_gabor = TRUE, downsample_rows = by[[1]], downsample_cols = by[[2]]), message)
    testthat::expect_error(gabor$gabor_feature_engine(matrix(img, 1), 6, 7, 2, 2, 3, 3, downsample_gabor = TRUE, downsample_rows = by[[1]], downsample_cols = by[[2]]), message)
  }
})


# speed
#------

testthat::test_that("gabor_feature_engine() needs about the time of two real convolutions per filter", {

  testthat::skip_on_cran()

  set.seed(8)
  images = lapply(1:3, function(i) random_image(28, 28))
  x = as_rows(images)
  kernel = matrix(runif(441), 21, 21)

  engine = function() gabor$gabor_feature_engine(x, 28, 28, 5, 8, 21, 21)
  convolutions = function() for (img in images) for (i in 1:80) convolution(img, kernel, mode = 'same')

  times = function(f) {
    res = system.time(f())
    c(cpu = sum(res[c('user.self', 'sys.self')]), elapsed = res[['elapsed']])
  }

  invisible(engine())                                    # it sets OpenMP to one thread, also for convolution()

  res = replicate(5, c(engine = times(engine), convolutions = times(convolutions)))          # the two cases in turns
  best = apply(res, 1, min)

  testthat::skip_if(best[['convolutions.elapsed']] > 1.5 * best[['convolutions.cpu']], 'the machine is too busy')

  testthat::expect_lt(best[['engine.cpu']] / best[['convolutions.cpu']], 2)
})


# C++ header for other packages
#------------------------------

testthat::test_that("another package can call inner_func_gabor() of the C++ header with the number and the size of the filters", {

  testthat::skip_on_cran()
  include = function(p) system.file('include', package = p)
  testthat::skip_if(include('RcppArmadillo') == '' || include('Rcpp') == '' || Sys.which('make') == '', 'no C++ headers or no make')

  folder = tempfile('gabor_header')
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE))

  writeLines(c('#include <RcppArmadillo.h>',
               '#include <OpenImageRheader.h>',
               'extern "C" SEXP gabor_of_row(SEXP data, SEXP row, SEXP args, SEXP down) {',
               '  BEGIN_RCPP',
               '  arma::mat x = Rcpp::as<arma::mat>(data);',
               '  Rcpp::IntegerVector a(args);',
               '  oimageR::Gabor_Features gab;',
               '  oimageR::gabor_feats_obj res = gab.inner_func_gabor(Rcpp::as<int>(row) - 1, x, a[0], a[1], a[2], a[3], a[4], a[5], a[6], a[7], Rcpp::as<bool>(down), false);',
               '  return Rcpp::List::create(Rcpp::Named("magnitude") = res.gabor_features_Magn, Rcpp::Named("energy_aptitude") = res.gabor_features);',
               '  END_RCPP',
               '}'), file.path(folder, 'gabor_header.cpp'))

  flags = paste0('-I"', c(include('OpenImageR'), include('Rcpp'), include('RcppArmadillo')), '"', collapse = ' ')
  writeLines(c(paste('PKG_CPPFLAGS =', flags), 'PKG_LIBS = $(LAPACK_LIBS) $(BLAS_LIBS) $(FLIBS)'), file.path(folder, 'Makevars'))

  # compiled in its own R process and folder
  code = paste0('setwd(', deparse(folder), '); tools::Rcmd(c("SHLIB", "gabor_header.cpp"))')
  log = suppressWarnings(system2(file.path(R.home('bin'), 'Rscript'), c('--vanilla', '-e', shQuote(code)), stdout = TRUE, stderr = TRUE))

  lib = file.path(folder, paste0('gabor_header', .Platform$dynlib.ext))
  testthat::expect_true(file.exists(lib), info = paste(utils::tail(log, 20), collapse = '\n'))
  testthat::skip_if_not(file.exists(lib))

  dll = dyn.load(lib)
  on.exit(dyn.unload(lib), add = TRUE, after = FALSE)
  symbol = getNativeSymbolInfo('gabor_of_row', dll)

  set.seed(10)
  x = as_rows(lapply(1:2, function(i) random_image(8, 9)))

  for (down in c(FALSE, TRUE)) {

    by = if (down) c(2L, 3L) else c(1L, 1L)
    engine = gabor$gabor_feature_engine(x, 8, 9, 2, 3, 5, 7, downsample_gabor = down, downsample_rows = by[1], downsample_cols = by[2])

    for (i in 1:2) {

      res = .Call(symbol, x, i, c(8L, 9L, by, 2L, 3L, 5L, 7L), down)
      ref = ref_features(matrix(x[i, ], 8, 9), 2, 3, 5, 7, by_row = by[1], by_col = by[2])

      testthat::expect_equal(lapply(res, as.vector), lapply(engine, function(m) m[i, ]))
      testthat::expect_equal(as.vector(res$energy_aptitude), as.vector(ref$energy_aptitude))
      testthat::expect_equal(as.vector(res$magnitude), as.vector(ref$magnitude))
    }
  }
})


# The next tests are the last ones, because the former code ended the R session here
#-----------------------------------------------------------------------------------

testthat::test_that("img_nrow times img_ncol has to be equal to the number of columns", {

  set.seed(9)
  x = matrix(runif(100), 5, 20)

  for (threads in 1:2) {

    for (size in list(c(4, 4), c(1, 19), c(3, 7), c(1, 21), c(10, 10), c(1e5, 1e5))) {                             # below and above 20 pixels
      testthat::expect_error(gabor$gabor_feature_engine(x, size[1], size[2], 2, 2, 3, 3, threads = threads), 'number of columns')
    }
    for (size in list(c(4, 5), c(5, 4), c(1, 20), c(20, 1), c(4.5, 5))) {
      testthat::expect_equal(dim(gabor$gabor_feature_engine(x, size[1], size[2], 2, 2, 3, 3, threads = threads)$magnitude), c(5, 40))
    }
  }
})


testthat::test_that("the sizes, the number of filters and the threads have to be at least 1", {

  args = list(img_data = matrix(1, 2, 1), img_nrow = 1, img_ncol = 1, scales = 1, orientations = 1, gabor_rows = 1, gabor_columns = 1, threads = 1)

  testthat::expect_equal(lapply(do.call(gabor$gabor_feature_engine, args), dim), list(magnitude = c(2, 1), energy_aptitude = c(2, 2)))

  for (name in names(args)[-1]) for (wrong in list(0.99, 0, -1, NA, NaN, Inf, 3e9, 'a', 1:2, NULL)) {

    changed = args
    changed[name] = list(wrong)
    testthat::expect_error(do.call(gabor$gabor_feature_engine, changed), name)
  }
})
