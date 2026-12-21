context("superpixel helpers: bounding boxes, Lab colours, binary files, C++ headers")


#------------------------------------------------------------------------------ reference implementations in base R

bbox_names = c('y_min', 'y_max', 'x_min', 'x_max', 'dif_y', 'dif_x', 'superpixel_segment')

ref_bbox = function(labels) {
  unq = sort(unique(as.vector(labels)))
  out = t(sapply(unq, function(l) {
    idx = which(labels == l, arr.ind = TRUE)
    r = range(idx[, 1])
    cl = range(idx[, 2])
    c(r, cl, diff(r) + 1, diff(cl) + 1, l)
  }))
  colnames(out) = bbox_names
  out
}

# the pixels of each box (counted inside of the box) that belong to the box of a smaller label
ref_overlap = function(labels) {
  bbox = ref_bbox(labels)
  used = matrix(FALSE, nrow(labels), ncol(labels))
  lapply(seq_len(nrow(bbox)), function(i) {
    r = bbox[i, 1]:bbox[i, 2]
    cl = bbox[i, 3]:bbox[i, 4]
    res = which(used[r, cl])
    used[r, cl] <<- TRUE
    as.numeric(res)
  })
}

ref_subset = function(labels, subset) {
  idx = which(matrix(labels %in% subset, nrow(labels), ncol(labels)), arr.ind = TRUE)
  r = range(idx[, 1])
  cl = range(idx[, 2])
  matrix(c(r, cl, diff(r) + 1, diff(cl) + 1), 1, 6, dimnames = list(NULL, bbox_names[1:6]))
}

# 'rgb' is an array with values from 0 to 1
ref_lab = function(rgb) {
  lin = ifelse(rgb <= 0.04045, rgb / 12.92, ((rgb + 0.055) / 1.055)^2.4)
  M = rbind(c(0.4124564, 0.3575761, 0.1804375), c(0.2126729, 0.7151522, 0.0721750), c(0.0193339, 0.1191920, 0.9503041))
  xyz = matrix(lin, ncol = 3) %*% t(M)
  xyz = sweep(xyz, 2, c(0.950456, 1.0, 1.088754), "/")
  f = ifelse(xyz > 0.008856, abs(xyz)^(1 / 3), (903.3 * xyz + 16) / 116)
  array(c(116 * f[, 2] - 16, 500 * (f[, 1] - f[, 2]), 200 * (f[, 2] - f[, 3])), dim(rgb))
}

pixel = function(r, g, b) array(c(r, g, b), c(1, 1, 3))

label_blocks = function(n, k) {                                             # n x n labels, k x k squares, labels 0, 1, 2, ...
  i = (seq_len(n) - 1) %/% (n / k)
  outer(i, i, function(a, b) a * k + b)
}


#------------------------------------------------------------------------------ superpixel_bbox()

testthat::test_that("superpixel_bbox() works for labels that start at 1, have gaps, are negative or have decimals", {

  testthat::expect_equal(superpixel_bbox(matrix(c(1, 1, 2, 2), 2, 2)), ref_bbox(matrix(c(1, 1, 2, 2), 2, 2)))
  testthat::expect_equal(superpixel_bbox(matrix(c(0, 0, 5, 5), 2, 2)), ref_bbox(matrix(c(0, 0, 5, 5), 2, 2)))
  testthat::expect_equal(superpixel_bbox(matrix(c(-3, 0.25, 0.5, 1e10), 2, 2)), ref_bbox(matrix(c(-3, 0.25, 0.5, 1e10), 2, 2)))
})


testthat::test_that("superpixel_bbox() equals a base R implementation, with and without the overlapping pixels", {

  set.seed(1)
  for (dims in list(c(1, 1), c(1, 7), c(7, 1), c(2, 2), c(9, 13), c(20, 6))) {
    for (labs in list(0, 0:3, 1:4, c(2, 5, 11), c(-2, 0.5, 7), 0:(prod(dims) - 1))) {
      m = matrix(labs[sample.int(length(labs), prod(dims), replace = TRUE)], dims[1], dims[2])
      res = superpixel_bbox(m, non_overlapping_superpixels = TRUE)
      testthat::expect_equal(superpixel_bbox(m), ref_bbox(m))
      testthat::expect_equal(res$bbox_matrix, ref_bbox(m))
      testthat::expect_equal(res$overlapping_pixs, ref_overlap(m))
    }
  }
})


testthat::test_that("superpixel_bbox() equals a base R implementation for the labels of superpixels() and a part of them", {

  im = readImage(system.file("tmp_images", "slic_im.png", package = "OpenImageR"))
  labels = suppressWarnings(superpixels(im, method = "slic", superpixel = 60, return_labels = TRUE))$labels

  for (m in list(labels, labels[40:120, 50:150], labels + 1)) {
    res = superpixel_bbox(m, non_overlapping_superpixels = TRUE)
    testthat::expect_equal(res$bbox_matrix, ref_bbox(m))
    testthat::expect_equal(res$overlapping_pixs, ref_overlap(m))
  }
})


testthat::test_that("the bounding boxes do not depend on the values of the labels and the input is not modified", {

  m = label_blocks(24, 4)
  copy = m + 0
  a = superpixel_bbox(m, TRUE)
  b = superpixel_bbox(m * 3 + 7, TRUE)

  testthat::expect_equal(a$bbox_matrix[, 1:6], b$bbox_matrix[, 1:6])
  testthat::expect_equal(a$bbox_matrix[, 7] * 3 + 7, b$bbox_matrix[, 7])
  testthat::expect_identical(a$overlapping_pixs, b$overlapping_pixs)
  testthat::expect_identical(m, copy)

  int = matrix(as.integer(m), 24, 24)
  testthat::expect_identical(superpixel_bbox(int), superpixel_bbox(m))
})


testthat::test_that("superpixel_bbox() gives a clear error for missing labels and for an empty matrix", {

  testthat::expect_error(superpixel_bbox(matrix(c(0, NA, 1, 1), 2, 2)), "missing")
  testthat::expect_error(superpixel_bbox(matrix(c(0L, NA, 1L, 1L), 2, 2)), "missing")
  testthat::expect_error(superpixel_bbox(matrix(0, 0, 0)), "empty")
})


testthat::test_that("the time of superpixel_bbox() does not grow with the number of labels", {

  testthat::skip_on_cran()

  m = label_blocks(1024, 32)                                                # 1024 labels
  elapsed = function(f) min(sapply(1:3, function(i) system.time(f())[["elapsed"]]))

  t_new = elapsed(function() superpixel_bbox(m))
  t_ref = elapsed(function() for (i in 1:3) unique(as.vector(m)))           # a fixed amount of work on the same pixels

  testthat::expect_lt(t_new, 5 * t_ref)
})


#------------------------------------------------------------------------------ superpixel_bbox_subset()

testthat::test_that("superpixel_bbox_subset() equals a base R implementation", {

  set.seed(2)
  for (i in 1:30) {
    d = sample(1:12, 2, replace = TRUE)
    m = matrix(sample(c(0:6, 9.5, -1), prod(d), replace = TRUE), d[1], d[2])
    present = unique(as.vector(m))
    s = present[sample.int(length(present), sample.int(length(present), 1))]
    testthat::expect_equal(superpixel_bbox_subset(m, s), ref_subset(m, s))
    testthat::expect_equal(superpixel_bbox_subset(m, c(s, rev(s))), ref_subset(m, s))        # order and duplicates do not matter
  }
})


testthat::test_that("the subset of one label is the row of this label in superpixel_bbox()", {

  m = label_blocks(24, 4)
  bbox = superpixel_bbox(m)
  for (l in 0:15) testthat::expect_equal(superpixel_bbox_subset(m, l), bbox[l + 1, 1:6, drop = FALSE])
  testthat::expect_equal(as.vector(superpixel_bbox_subset(m, 0:15)), c(1, 24, 1, 24, 24, 24))
})


testthat::test_that("superpixel_bbox_subset() gives a clear error if the subset is empty or no label exists", {

  m = matrix(0:3 + 0, 2, 2)
  testthat::expect_error(superpixel_bbox_subset(m, 99), "superpixel_subset")
  testthat::expect_error(superpixel_bbox_subset(m, c(-1, 4)), "superpixel_subset")
  testthat::expect_error(superpixel_bbox_subset(m, NA_real_), "superpixel_subset")
  testthat::expect_error(superpixel_bbox_subset(m, numeric(0)), "superpixel_subset")
  testthat::expect_error(superpixel_bbox_subset(matrix(0, 0, 0), 1), "empty")
})


testthat::test_that("superpixel_bbox_subset() stops before the search if no label is left (empty subset or only NA)", {

  # 0, 1 and 2 values in the subset, none of them a label to look for: the same error as before, and no step from the
  # null data pointer of an empty matrix (undefined behaviour that the UBSan builds report)

  msg = "None of the labels in 'superpixel_subset' exists in the input matrix!"
  for (m in list(matrix(0:3 + 0, 2, 2), matrix(5, 1, 1), matrix(c(1, NA), 1, 2))) {
    testthat::expect_error(superpixel_bbox_subset(m, numeric(0)), msg, fixed = TRUE)
    testthat::expect_error(superpixel_bbox_subset(m, integer(0)), msg, fixed = TRUE)
    testthat::expect_error(superpixel_bbox_subset(m, NA_real_), msg, fixed = TRUE)
    testthat::expect_error(superpixel_bbox_subset(m, c(NA_real_, NaN)), msg, fixed = TRUE)
    testthat::expect_error(superpixel_bbox_subset(m, c(NA_real_, 99)), msg, fixed = TRUE)
  }

  # one label left after the missing values are removed: the box of this label, as before

  m = matrix(0:3 + 0, 2, 2)
  testthat::expect_warning(res <- superpixel_bbox_subset(m, c(NA_real_, 3)), "NA")
  testthat::expect_equal(as.vector(res), c(2, 2, 2, 2, 1, 1))
  testthat::expect_equal(as.vector(superpixel_bbox_subset(matrix(5, 1, 1), 5)), c(1, 1, 1, 1, 1, 1))
})


testthat::test_that("superpixel_bbox_subset() warns if only some of the labels exist and returns the box of the others", {

  m = matrix(c(0, 1, 2, NA), 2, 2)
  testthat::expect_warning(res <- superpixel_bbox_subset(m, c(0, 1, 99)), "99")
  testthat::expect_equal(res, ref_subset(m, c(0, 1)))
  testthat::expect_warning(res <- superpixel_bbox_subset(m, c(2, NA)), "superpixel_subset")
  testthat::expect_equal(res, ref_subset(m, 2))
  testthat::expect_silent(superpixel_bbox_subset(m, c(0, 2)))
})


testthat::test_that("the warning of superpixel_bbox_subset() shows the labels that do not exist with all digits", {

  m = matrix(0:3 + 0, 2, 2)
  shown = function(subset) {                                                # the labels in the warning
    msg = tryCatch({ superpixel_bbox_subset(m, subset); "" }, warning = function(w) conditionMessage(w))
    strsplit(sub("^.*: *", "", msg), " ")[[1]]
  }

  testthat::expect_identical(shown(c(0, 1234568)), "1234568")
  testthat::expect_identical(shown(c(0, 1234568, 1234567, -7654321)), c("-7654321", "1234567", "1234568"))
  testthat::expect_identical(shown(c(0, NA, 1234568)), c("NA", "1234568"))
  testthat::expect_identical(shown(c(0, 99, 0.1, 100000, 1e6, 1e10)), c("0.1", "99", "100000", "1000000", "10000000000"))

  # below, at and above 6 digits (the default of C++ streams), 15 digits and 17 digits (enough for each number)

  testthat::expect_identical(shown(c(0, 99999, 999999, 1000001)), c("99999", "999999", "1000001"))
  testthat::expect_identical(shown(c(0, 99999999999999, 999999999999999)), c("99999999999999", "999999999999999"))
  testthat::expect_identical(shown(c(0, 2^53 - 1, 2^53)), c("9007199254740991", "9007199254740992"))
  testthat::expect_identical(shown(c(0, 0.3, 0.1 + 0.2)), c("0.3", "0.30000000000000004"))

  set.seed(5)
  labels = sort(c(123456.5, 1234567.25, 1e15, 1e15 + 1, 1 / 3, 1e-7, 1.5e300, -2^31, 2^32 + 1, runif(50, 4, 1e7), round(runif(50, 4, 1e12))))
  groups = split(labels, (seq_along(labels) - 1) %/% 20)                    # R cuts a warning after 1000 characters
  res = as.numeric(unlist(lapply(groups, function(g) shown(c(0, g)))))
  testthat::expect_length(res, length(labels))
  testthat::expect_lt(max(abs(res - labels) / abs(labels)), 1e-15)          # as.numeric() can round the last bit on some platforms
})


#------------------------------------------------------------------------------ RGB_to_Lab()

testthat::test_that("RGB_to_Lab() gives the same result for an image with values from 0 to 1 and from 0 to 255", {

  im = readImage(system.file("tmp_images", "2.jpg", package = "OpenImageR"))
  testthat::expect_lte(max(im), 1)
  res = RGB_to_Lab(im)

  testthat::expect_equal(res, RGB_to_Lab(round(im * 255)))
  testthat::expect_gt(diff(range(res)), 50)
})


testthat::test_that("RGB_to_Lab() equals a base R implementation, also for values with decimals", {

  set.seed(3)
  x = array(runif(20 * 15 * 3), c(20, 15, 3))

  testthat::expect_equal(RGB_to_Lab(x), ref_lab(x))
  testthat::expect_equal(RGB_to_Lab(x * 255), ref_lab(x))
  testthat::expect_equal(RGB_to_Lab(round(x * 255)), ref_lab(round(x * 255) / 255))
})


testthat::test_that("RGB_to_Lab() is close to grDevices::convertColor()", {

  # convertColor() uses slightly different matrices and white points, therefore the tolerance

  grid = as.matrix(expand.grid(r = seq(0, 1, 0.25), g = seq(0, 1, 0.25), b = seq(0, 1, 0.25)))
  ref = grDevices::convertColor(grid, from = "sRGB", to = "Lab", to.ref.white = "D65")
  res = matrix(RGB_to_Lab(array(grid, c(nrow(grid), 1, 3))), ncol = 3)

  testthat::expect_lt(max(abs(res - unname(ref))), 0.5)
})


testthat::test_that("RGB_to_Lab() gives the closed-form values for black, white and gray pixels", {

  testthat::expect_equal(as.vector(RGB_to_Lab(pixel(0, 0, 0))), c(0, 0, 0), tolerance = 1e-10)
  testthat::expect_lt(max(abs(as.vector(RGB_to_Lab(pixel(1, 1, 1))) - c(100, 0, 0))), 0.02)
  testthat::expect_lt(max(abs(as.vector(RGB_to_Lab(pixel(255, 255, 255))) - c(100, 0, 0))), 0.02)

  gray = seq(0, 1, length.out = 101)
  lab = RGB_to_Lab(array(gray, c(101, 1, 3)))
  testthat::expect_true(all(diff(lab[, 1, 1]) > 0))
  testthat::expect_lt(max(abs(lab[, 1, 2:3])), 0.02)
})


testthat::test_that("RGB_to_Lab() scales an image only if its maximum is at most 1", {

  below = pixel(0.2, 0.5, 1 - 1e-9)
  at = pixel(0.2, 0.5, 1)
  above = pixel(0.2, 0.5, 1 + 1e-9)

  testthat::expect_equal(RGB_to_Lab(below), ref_lab(below))
  testthat::expect_equal(RGB_to_Lab(at), ref_lab(at))
  testthat::expect_equal(RGB_to_Lab(above), ref_lab(above / 255))
})


testthat::test_that("RGB_to_Lab() equals the base R implementation on both sides of the thresholds of the formulas", {

  eps = c(-1e-6, 0, 1e-6)
  channel = 0.04045 + eps
  x = array(channel, c(3, 1, 3))
  testthat::expect_equal(RGB_to_Lab(x), ref_lab(x))

  lin = 0.008856 + eps                                                      # the relative luminance of a gray pixel
  g = ifelse(lin <= 0.04045 / 12.92, lin * 12.92, 1.055 * lin^(1 / 2.4) - 0.055)
  y = array(g, c(3, 1, 3))
  testthat::expect_equal(RGB_to_Lab(y), ref_lab(y))
  testthat::expect_lt(max(abs(diff(RGB_to_Lab(y)[, 1, 1]))), 0.01)
})


testthat::test_that("a missing pixel is missing in the result of RGB_to_Lab() and does not change the others", {

  set.seed(4)
  x = array(runif(4 * 5 * 3), c(4, 5, 3))
  for (value in c(NA, NaN)) {
    for (scale in c(1, 255)) {
      y = x * scale
      y[1, 1, 1] = value
      y[3, 2, 3] = value
      miss = matrix(FALSE, 4, 5)
      miss[1, 1] = miss[3, 2] = TRUE
      res = RGB_to_Lab(y)
      ref = ref_lab(x)
      testthat::expect_true(all(is.na(res[array(miss, dim(x))])))
      testthat::expect_equal(res[!array(miss, dim(x))], ref[!array(miss, dim(x))])
    }
  }
  testthat::expect_true(all(is.na(RGB_to_Lab(array(NA_real_, c(2, 2, 3))))))
})


testthat::test_that("RGB_to_Lab() accepts only arrays with 3 slices and does not modify its input", {

  for (slices in c(1, 2, 4)) {
    testthat::expect_error(RGB_to_Lab(array(0.5, c(4, 4, slices))), "third dimension is equal to 3")
  }
  x = array(c(0.1, 0.6), c(4, 4, 3))
  copy = x + 0
  res = RGB_to_Lab(x)
  testthat::expect_identical(dim(res), dim(x))
  testthat::expect_identical(x, copy)
})


#------------------------------------------------------------------------------ load_binary()

testthat::test_that("load_binary() gives an error with the path if the file does not exist or can not be read", {

  path = file.path(tempdir(), "openimager_does_not_exist.bin")
  testthat::expect_error(load_binary(path, "2d"), "openimager_does_not_exist.bin", fixed = TRUE)
  testthat::expect_error(load_binary(path, "3d"), "openimager_does_not_exist.bin", fixed = TRUE)
})


testthat::test_that("load_binary() returns the saved data of superpixels()", {

  im = readImage(system.file("tmp_images", "slic_im.png", package = "OpenImageR"))[1:60, 1:50, 1:3]
  path = tempfile(fileext = ".bin")
  on.exit(unlink(path))

  res3 = suppressWarnings(superpixels(im, superpixel = 10, return_slic_data = TRUE, write_slic = path))
  testthat::expect_equal(load_binary(path, "3d"), res3$slic_data)

  res2 = suppressWarnings(superpixels(im[, , 1], superpixel = 10, return_slic_data = TRUE, write_slic = path))
  testthat::expect_equal(load_binary(path, "2d"), res2$slic_data)

  testthat::expect_error(load_binary(path, "4d"), "type")
})


#------------------------------------------------------------------------------ headers for other packages

testthat::test_that("the definitions of the SLIC and SLICO headers are inline and inside of the include guard", {

  for (cls in c("SLIC", "SLICO")) {
    code = readLines(system.file("include", paste0(cls, ".h"), package = "OpenImageR"), warn = FALSE)
    code = trimws(sub("//.*$", "", code), which = "right")
    code = code[nzchar(code)]
    defs = grep(paste0("^[A-Za-z:]*( [A-Za-z:]+)* ?", cls, "::~?[A-Za-z0-9_]+ ?\\("), code, value = TRUE)

    testthat::expect_gt(length(defs), 10)
    testthat::expect_identical(grep("^inline ", defs, value = TRUE, invert = TRUE), character(0))
    testthat::expect_identical(tail(code, 1), "#endif")
  }
})


testthat::test_that("two source files can include the C++ headers, also twice", {

  testthat::skip_on_cran()
  include = function(p) system.file("include", package = p)
  testthat::skip_if(include("RcppArmadillo") == "" || include("Rcpp") == "" || Sys.which("make") == "", "no C++ headers or no make")

  folder = tempfile("headers")
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE))

  for (f in c("one", "two")) {
    writeLines(c("#include <RcppArmadillo.h>", "#include <SLIC.h>", "#include <SLICO.h>", "#include <SLIC.h>", "#include <SLICO.h>",
                 paste0("extern \"C\" SEXP ", f, "() { SLIC a; SLICO b; return R_NilValue; }")), file.path(folder, paste0(f, ".cpp")))
  }
  flags = paste0("-I\"", c(include("OpenImageR"), include("Rcpp"), include("RcppArmadillo")), "\"", collapse = " ")
  writeLines(c(paste("PKG_CPPFLAGS =", flags), "PKG_LIBS = $(LAPACK_LIBS) $(BLAS_LIBS) $(FLIBS)"), file.path(folder, "Makevars"))
  user = file.path(folder, "user_makevars")
  writeLines(c("CXXFLAGS = -O0", "CXX11FLAGS = -O0", "CXX14FLAGS = -O0", "CXX17FLAGS = -O0", "CXX20FLAGS = -O0"), user)

  # compiled in its own R process and folder
  code = paste0("setwd('", folder, "'); tools:::.shlib_internal(c('-o', paste0('two_files', .Platform$dynlib.ext), 'one.cpp', 'two.cpp'))")
  log = suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c("-e", shQuote(code)), stdout = TRUE, stderr = TRUE,
                                 env = c(paste0("R_MAKEVARS_USER=", shQuote(user)), "MAKEFLAGS=-j2")))

  testthat::expect_false(any(grepl("multiple definition|redefinition|duplicate symbol", log)))
  testthat::expect_true(file.exists(file.path(folder, paste0("two_files", .Platform$dynlib.ext))), info = paste(utils::tail(log, 20), collapse = "\n"))
})
