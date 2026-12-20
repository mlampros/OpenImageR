
context("superpixels: limits of the input")


labels_of = function(x, method, k, ...) superpixels(x, method, k, return_labels = TRUE, ...)$labels

# every pixel has a label and the labels are 0, 1, ..., max
valid_labels = function(lab, dims) identical(dim(lab), as.integer(dims)) && setequal(lab, 0:max(lab))


# SLIC in base R for a gray image with whole values from 0 to 255 (slow, only for small images)
slic_reference = function(m, k, compactness = 20) {

  H = nrow(m); W = ncol(m); sz = H * W
  v = as.vector(t(m)) / 255                                             # row by row, as in the C++ code
  v = ifelse(v <= 0.04045, v / 12.92, ((v + 0.055) / 1.055)^2.4)
  f = function(x) ifelse(x > 0.008856, x^(1/3), (903.3 * x + 16) / 116)
  fx = f((v * 0.4124564 + v * 0.3575761 + v * 0.1804375) / 0.950456)
  fy = f(v * 0.2126729 + v * 0.7151522 + v * 0.0721750)
  fz = f((v * 0.0193339 + v * 0.1191920 + v * 0.9503041) / 1.088754)
  L = 116 * fy - 16; A = 500 * (fx - fy); B = 200 * (fy - fz)
  px = (seq_len(sz) - 1) %% W; py = (seq_len(sz) - 1) %/% W

  step = max(1, floor(sqrt(floor(0.5 + sz / k)) + 0.5))
  strips = function(n) max(1, if (step * floor(0.5 + n / step) > n) floor(0.5 + n / step) - 1 else floor(0.5 + n / step))
  centres = function(n) {
    s = strips(n); i = seq_len(s) - 1
    i * step + min(step %/% 2, n - 1) + trunc(i * ((n - step * s) / s))
  }
  sx = rep(centres(W), times = strips(H)); sy = rep(centres(H), each = strips(W))
  at = sy * W + sx + 1
  sl = L[at]; sa = A[at]; sb = B[at]
  weight = 1 / ((step / compactness) * (step / compactness))
  lab = rep(0, sz)

  for (iter in 1:10) {
    best = rep(Inf, sz)
    for (n in seq_along(sx)) {
      i = which(py >= trunc(max(0, sy[n] - step)) & py < trunc(min(H, sy[n] + step)) &
                px >= trunc(max(0, sx[n] - step)) & px < trunc(min(W, sx[n] + step)))
      d = (L[i] - sl[n])^2 + (A[i] - sa[n])^2 + (B[i] - sb[n])^2 + ((px[i] - sx[n])^2 + (py[i] - sy[n])^2) * weight
      closer = d < best[i]
      best[i[closer]] = d[closer]
      lab[i[closer]] = n
    }
    for (i in which(lab == 0)) lab[i] = which.min((px[i] - sx)^2 + (py[i] - sy)^2)
    add = function(x) { s = numeric(length(sx)); for (i in seq_len(sz)) s[lab[i]] = s[lab[i]] + x[i]; s * (1 / pmax(1, tabulate(lab, length(sx)))) }
    sl = add(L); sa = add(A); sb = add(B); sx = add(px); sy = add(py)
  }

  out = rep(-1, sz); label = 0; adjacent = 0                            # join the small segments to a neighbour
  small = (sz %/% max(1, sz %/% step^2)) %/% 4
  near = function(i) c(if (px[i] > 0) i - 1, if (py[i] > 0) i - W, if (px[i] < W - 1) i + 1, if (py[i] < H - 1) i + W)
  for (i in seq_len(sz)) {
    if (out[i] >= 0) next
    seen = out[near(i)]
    if (any(seen >= 0)) adjacent = utils::tail(seen[seen >= 0], 1)
    out[i] = label; todo = i; c1 = 1
    while (c1 <= length(todo)) {
      nb = near(todo[c1]); nb = nb[out[nb] < 0 & lab[nb] == lab[i]]
      out[nb] = label; todo = c(todo, nb); c1 = c1 + 1
    }
    if (length(todo) <= small) out[todo] = adjacent else label = label + 1
  }
  matrix(out, H, W, byrow = TRUE)
}


testthat::test_that("lab_data of a gray image is the lightness", {

  g = matrix(c(0, 5, 60, 128, 200, 255), 14, 15)
  reference = grDevices::convertColor(matrix(as.vector(g) / 255, length(g), 3), from = "sRGB", to = "Lab")[, 1]

  for (method in c("slic", "slico")) {
    res = superpixels(g, method, 4, return_lab_data = TRUE, return_slic_data = TRUE)
    testthat::expect_equal(as.vector(res$lab_data), as.vector(reference), tolerance = 0.01)
    rgb = superpixels(array(g, c(dim(g), 3)), method, 4, return_lab_data = TRUE)
    testthat::expect_equal(res$lab_data, rgb$lab_data[, , 1])
  }
})


testthat::test_that("lab_data of a gray image does not need return_slic_data", {

  g = matrix(c(0, 5, 60, 128, 200, 255), 14, 15)

  for (method in c("slic", "slico")) {
    only_lab = superpixels(g, method, 4, return_lab_data = TRUE)
    both = superpixels(g, method, 4, return_lab_data = TRUE, return_slic_data = TRUE)
    testthat::expect_equal(only_lab$lab_data, both$lab_data)
    testthat::expect_length(only_lab$slic_data, 0)
  }
})


testthat::test_that("a value above 255 is never used as another colour", {

  im = array(0, c(10, 10, 3))
  im[, , 2] = 300                                                       # more than full green: nothing can be darker than pure green
  green = grDevices::convertColor(matrix(c(0, 1, 0), 1), from = "sRGB", to = "Lab")[1, 1]

  for (method in c("slic", "slico")) {
    lightness = tryCatch(superpixels(im, method, 4, return_lab_data = TRUE)$lab_data[, , 1], error = function(e) NULL)
    testthat::expect_true(is.null(lightness) || all(lightness >= green - 1))
  }
})


testthat::test_that("the pixel values have to be finite and between 0 and 255", {

  ok = matrix(100, 14, 15)

  for (method in c("slic", "slico")) {
    for (value in c(256, 65535, -1, -40, 1e300)) {
      x = ok; x[3, 4] = value
      testthat::expect_error(superpixels(x, method, 4), "between 0 and 255")
    }
    for (value in c(NA, NaN, Inf, -Inf)) {
      x = ok; x[3, 4] = value
      testthat::expect_error(superpixels(x, method, 4), "missing or infinite")
    }
    testthat::expect_error(suppressWarnings(superpixels(matrix(c(-1, 1), 14, 15), method, 4)), "between 0 and 255")

    cut = function(x) superpixels(x, method, 4, return_labels = TRUE, return_slic_data = TRUE)
    for (value in list(c(0, 0), c(255, 255), c(255.999, 255), c(-0.999, 0), c(-1e-14, 0))) {       # the decimals are cut off
      x = y = ok; x[3, 4] = value[1]; y[3, 4] = value[2]
      testthat::expect_identical(cut(x), cut(y))
    }
  }
})


testthat::test_that("an output file that can not be written is an error", {

  g = matrix(c(0, 60, 200), 14, 15)

  for (x in list(g, array(g, c(dim(g), 3)))) {
    path = file.path(tempfile("missing_folder"), "out.bin")
    res = tryCatch(superpixels(x, "slic", 4, write_slic = path), error = function(e) conditionMessage(e))
    testthat::expect_true(file.exists(path) || grepl("could not be saved", res[[1]][1]))

    path = tempfile(fileext = ".bin")
    res = superpixels(x, "slic", 4, write_slic = path, return_slic_data = TRUE)
    testthat::expect_equal(load_binary(path, if (is.matrix(x)) "2d" else "3d"), res$slic_data)
    unlink(path)
  }
})


testthat::test_that("'slico' works for every number of superpixels from 1 to 150", {

  path = system.file("tmp_images", "slic_im.png", package = "OpenImageR")
  im = readImage(path)[1:60, 1:80, 1:3] * 255

  for (k in 1:150) {
    lab = tryCatch(labels_of(im, "slico", k), error = function(e) matrix(-1))
    testthat::expect_true(valid_labels(lab, c(60, 80)), info = paste("superpixel =", k))
  }
})


testthat::test_that("the number of superpixels has to be at least 1, and the method 'slic' or 'slico'", {

  g = matrix(c(0, 60, 200), 14, 15)

  for (k in list(-5, NA_integer_)) {
    testthat::expect_error(superpixels(g, "slico", k), "at least 1")
  }
  testthat::expect_error(superpixels(g, "other", 4), "Invalid 'method' parameter!")
})


testthat::test_that("repeated calls do not use more and more memory", {

  testthat::skip_on_cran()
  testthat::skip_if_not(file.exists("/proc/self/status"))

  size_mb = function() as.numeric(gsub("\\D", "", grep("^VmSize", readLines("/proc/self/status"), value = TRUE))) / 1024
  g = matrix(c(0, 60, 200, 90), 500, 500)
  run = function(n) for (i in seq_len(n)) {
    superpixels(g, "slic", 50)
    try(superpixels(g, "other", 50), silent = TRUE)
  }
  run(5); gc()
  before = size_mb()
  run(20); gc()
  testthat::expect_lt(size_mb() - before, 15)                           # 20 lost label buffers alone are 19 MB
})


#------------------------------------------------------------------
# the next tests stop the R session if there are pixels without label
#------------------------------------------------------------------

testthat::test_that("'slic' equals a base R implementation", {

  testthat::skip_on_cran()

  set.seed(1)
  for (d in list(c(1, 1), c(1, 9), c(9, 1), c(5, 30), c(9, 11), c(14, 10))) {
    n = prod(d)
    for (values in list(7, c(0, 255), 0:255)) {                         # a constant image, many ties, few ties
      m = matrix(values[sample.int(length(values), n, TRUE)], d[1], d[2])
      for (k in unique(pmax(1, c(1, 2, 3, n %/% 4, n - 1, n)))) {
        testthat::expect_equal(labels_of(m, "slic", k), slic_reference(m, k),
                               info = paste(d[1], "x", d[2], "superpixel =", k))
      }
    }
  }
})


testthat::test_that("every pixel gets a label, for all image shapes and numbers of superpixels", {

  set.seed(2)
  for (method in c("slic", "slico")) {
    for (d in list(c(1, 1), c(1, 30), c(30, 1), c(2, 25), c(10, 100), c(28, 20), c(28, 28))) {
      n = prod(d)
      m = matrix(sample(0:255, n, TRUE), d[1], d[2])
      for (k in unique(c(1:6, max(1, n %/% 2), max(1, n - 1), n, n + 1, 2 * n, 2 * n + 1, 10 * n))) {
        lab = labels_of(m, method, k)
        testthat::expect_true(valid_labels(lab, d), info = paste(method, d[1], "x", d[2], "superpixel =", k))
        if (k > n) testthat::expect_identical(lab, labels_of(m, method, n))
      }
    }
    testthat::expect_error(superpixels(m, method, 0), "at least 1")
  }
})


testthat::test_that("'slic' needs a finite compactness, 'slico' does not use it", {

  g = matrix(c(0, 60, 200), 14, 15)

  for (value in c(NA, NaN, Inf, -Inf)) {
    testthat::expect_error(superpixels(g, "slic", 4, compactness = value), "finite number")
    testthat::expect_identical(labels_of(g, "slico", 4, compactness = value), labels_of(g, "slico", 4))
  }
  for (value in c(0, 1e-200, 20, 1e200)) {
    testthat::expect_true(valid_labels(labels_of(g, "slic", 4, compactness = value), dim(g)))
  }
})


testthat::test_that("a number of superpixels above the number of pixels, also above the biggest integer, is reduced to it", {

  set.seed(3)
  m = matrix(sample(0:255, 80, TRUE), 8, 10)
  big = .Machine$integer.max

  for (x in list(m, array(m, c(dim(m), 3)))) {
    for (method in c("slic", "slico")) {
      at_limit = labels_of(x, method, 80)
      for (k in list(80.5, 81, 81L, 1e9, big - 1, big, big + 0.5, big + 1, 1e10, 1e300, Inf)) {
        testthat::expect_identical(labels_of(x, method, k), at_limit, info = paste(method, "superpixel =", k))
      }
      testthat::expect_identical(labels_of(x, method, 79.9), labels_of(x, method, 79L))          # below the limit the decimals are cut off
      for (k in list(0.9, 0, -1, -big, -big - 1, -1e10, -Inf, NaN, NA, NA_real_)) {
        testthat::expect_error(suppressWarnings(superpixels(x, method, k)), "at least 1")      # R warns about a value below the smallest integer
      }
      for (k in list(c(100, 200), numeric(0))) {                                                # not a single number: an error, as before
        testthat::expect_error(superpixels(x, method, k), "single value")
      }
    }
  }
  testthat::expect_error(superpixels(matrix(0, 0, 0), "slic", Inf), "empty")
})
