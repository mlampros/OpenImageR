context("values of HOG_apply(), hash_apply() and getAffineTransform()")


quiet = function(expr) {

  utils::capture.output(res <- expr)
  res
}

# images that are not square, with ties and a duplicate; 64 and 128 pixels are resized without rounding

make_images = function(n, rows, columns, seed) {

  set.seed(seed)
  images = lapply(seq_len(n), function(i) matrix(as.double(sample(0:255, rows * columns, replace = TRUE)), rows, columns))
  images[[2]] = matrix(as.double(sample(0:2, rows * columns, replace = TRUE)), rows, columns)
  images[[3]] = images[[1]]
  images
}


testthat::test_that("HOG_apply() equals HOG() of each image, for a matrix, a data frame and an array, with 1 and with 2 threads", {

  for (size in list(c(28, 28), c(15, 22))) {

    images = make_images(20, size[1], size[2], 1)
    x = t(sapply(images, as.vector))
    arr = array(unlist(images), c(size, 20))

    for (cells in c(1, 3)) {

      one = t(sapply(images, HOG, cells = cells, orientations = 5))

      for (threads in 1:2) {

        testthat::expect_identical(quiet(HOG_apply(x, cells, 5, size[1], size[2], threads)), one)
        testthat::expect_identical(quiet(HOG_apply(as.data.frame(x), cells, 5, size[1], size[2], threads)), one)
        testthat::expect_identical(quiet(HOG_apply(arr, cells, 5, threads = threads)), one)
      }
    }
  }
})


testthat::test_that("the HOG of an image with one edge has the gradient of the edge in one orientation", {

  m = matrix(0, 12, 12)
  m[, 7:12] = 1

  # the edge is between the pixels 6 and 7. The cell in the middle has the pixels 5 to 8, so its gradient is 4 for 2 * 4 pixels, divided by the 144 pixels of the image.
  # The kernel is flipped (a convolution): the direction is the one of decreasing values. With 5 orientations of 72 degrees, 0, 90, 180 and 270 degrees are in the orientations 1, 2, 3 and 4.

  middle_cell = function(x) HOG(x, 3, 5)[4 * 5 + 1:5]
  one = function(k) replace(numeric(5), k, 4 * 8 / 144)

  testthat::expect_equal(middle_cell(1 - m), one(1))
  testthat::expect_equal(middle_cell(t(1 - m)), one(2))
  testthat::expect_equal(middle_cell(m), one(3))
  testthat::expect_equal(middle_cell(t(m)), one(4))
})


testthat::test_that("hash_apply() equals the hash of each image, for a matrix and an array, with 1 and with 2 threads", {

  images = make_images(20, 64, 128, 2)
  x = t(sapply(images, as.vector))
  arr = array(unlist(images), c(64, 128, 20))

  for (resize in c('nearest', 'bilinear')) {

    one = list(phash = function(m, MODE) phash(m, 8, 4, MODE, resize),
               average_hash = function(m, MODE) average_hash(m, 8, MODE, resize),
               dhash = function(m, MODE) dhash(m, 8, MODE, resize))

    for (method in names(one)) {

      binary = t(sapply(images, one[[method]], MODE = 'binary'))
      hash = sapply(images, one[[method]], MODE = 'hash')

      for (threads in 1:2) {

        testthat::expect_identical(quiet(hash_apply(x, 64, 128, 8, 4, method, 'binary', threads, resize)), binary)
        testthat::expect_identical(quiet(hash_apply(arr, 64, 128, 8, 4, method, 'binary', threads, resize)), binary)
        testthat::expect_identical(as.vector(quiet(hash_apply(x, 64, 128, 8, 4, method, 'hash', threads, resize))), hash)
        testthat::expect_identical(as.vector(quiet(hash_apply(arr, 64, 128, 8, 4, method, 'hash', threads, resize))), hash)
      }
    }
  }
})


testthat::test_that("getAffineTransform() maps the original points to the transformed points", {

  original = matrix(c(0, 0, 600, 0, 0, 600), 3, 2, byrow = TRUE)
  transformed = matrix(c(50, 0, 600, 50, 0, 550), 3, 2, byrow = TRUE)

  M = getAffineTransform(original, transformed)

  testthat::expect_equal(t(M %*% rbind(t(original), 1)), transformed)
  testthat::expect_equal(M, unname(t(solve(cbind(original, 1), transformed))))

  testthat::expect_equal(getAffineTransform(original, original), cbind(diag(2), 0))
  testthat::expect_equal(getAffineTransform(original, original + 5), cbind(diag(2), 5))

  set.seed(3)
  for (i in 1:10) {

    p = matrix(runif(6, -100, 100), 3, 2)
    q = matrix(runif(6, -100, 100), 3, 2)
    testthat::expect_equal(t(getAffineTransform(p, q) %*% rbind(t(p), 1)), q)
  }
})
