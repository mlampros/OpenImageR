context("input of the HOG and the hash functions")


# References in base R, independent of the C++ code
#--------------------------------------------------

# sum of the 3 x 3 neighbours of each pixel (0 outside of the image) times the weights of the flipped kernel

ref_conv = function(m, kernel) {

  pad = matrix(0, nrow(m) + 2, ncol(m) + 2)
  pad[seq_len(nrow(m)) + 1, seq_len(ncol(m)) + 1] = m
  kernel = kernel[3:1, 3:1]

  out = matrix(0, nrow(m), ncol(m))
  for (i in 1:3) for (j in 1:3) out = out + kernel[i, j] * pad[seq_len(nrow(m)) + i - 1, seq_len(ncol(m)) + j - 1]
  out
}

ref_hog = function(m, cells, orientations) {

  sobel_x = matrix(c(-1, -2, -1, 0, 0, 0, 1, 2, 1), 3, 3)
  Ix = ref_conv(m, sobel_x)
  Iy = ref_conv(m, t(sobel_x))

  size = sqrt(Ix^2 + Iy^2) / length(m)
  angle = atan2(Iy, Ix)
  angle[is.nan(angle) | is.na(angle)] = 0                  # a missing gradient is counted in the first orientation
  angle[angle < 0] = angle[angle < 0] + 2 * pi
  bin = floor(angle / (2 * pi / orientations))

  h = nrow(m) %/% cells
  w = ncol(m) %/% cells
  out = c()

  for (cell_col in seq_len(cells) - 1) {
    for (cell_row in seq_len(cells) - 1) {
      r = cell_row * h + seq_len(h)
      k = cell_col * w + seq_len(w)
      for (b in seq_len(orientations) - 1) out = c(out, sum(size[r, k][bin[r, k] == b]))
    }
  }
  out
}

ref_low_freq = function(m, hash_size) {

  n = nrow(m)
  D = outer(seq_len(hash_size) - 1, seq_len(n) - 1, function(k, i) cos(pi / n * (i + 0.5) * k))
  D %*% m %*% t(D)
}

quiet = function(expr) {

  utils::capture.output(res <- expr)
  res
}

random_image = function(rows, columns, values = 0:255) matrix(as.double(sample(values, rows * columns, replace = TRUE)), rows, columns)

# one image per row, as HOG_apply() and hash_apply() read them: 'rows' and 'columns' of the images, column by column

as_rows = function(images) t(sapply(images, as.vector))

as_array = function(images) array(unlist(images), c(dim(images[[1]]), length(images)))

new_folder = function() {

  path = tempfile('images_')
  dir.create(path)
  paste0(path, '/')
}


# HOG
#----

testthat::test_that("HOG() equals a base R implementation", {

  set.seed(1)

  for (size in list(c(9, 9), c(10, 13), c(28, 28), c(3, 3), c(1, 6), c(2, 2))) {

    for (values in list(0:255, 0:2, 7)) {                  # random values, ties and a constant image

      m = matrix(as.double(rep_len(values, prod(size))[sample(prod(size))]), size[1], size[2])

      for (cells in 1:3) {

        for (orientations in c(1, 4, 6, 9)) testthat::expect_equal(HOG(m, cells, orientations), ref_hog(m, cells, orientations))
      }
    }
  }
})


testthat::test_that("a missing pixel gives a missing value in the cells next to it and nowhere else", {

  set.seed(2)
  m = random_image(12, 12)
  complete = HOG(m, 3, 6)

  # cells of 4 x 4 pixels: (6, 6) has all neighbours in the cell in the middle, (4, 4) is at the corner of 4 cells

  for (pixel in list(c(6, 6), c(4, 4), c(1, 1), c(12, 12), c(5, 8))) {

    rows = unique((pmin(pmax(pixel[1] + -1:1, 1), 12) - 1) %/% 4)
    columns = unique((pmin(pmax(pixel[2] + -1:1, 1), 12) - 1) %/% 4)
    cells = as.vector(outer(rows, columns, function(r, k) k * 3 + r))

    for (value in c(NaN, NA, Inf, -Inf)) {

      x = m
      x[pixel[1], pixel[2]] = value
      res = HOG(x, 3, 6)

      if (is.na(value)) {

        testthat::expect_identical(which(is.na(res)), as.integer(sort(cells * 6 + 1)))}

      else {                                               # a cell that only has a diagonal neighbour of an infinite pixel is infinite, not missing

        testthat::expect_equal(unique((which(!is.finite(res)) - 1) %/% 6), sort(cells))
      }

      other_cells = !(rep(0:8, each = 6) %in% cells)
      testthat::expect_identical(res[other_cells], complete[other_cells])
      testthat::expect_equal(is.na(res), is.na(ref_hog(x, 3, 6)))
      testthat::expect_equal(res[!is.na(res)], ref_hog(x, 3, 6)[!is.na(res)])
    }
  }
})


testthat::test_that("HOG() of an image with missing values only, of a data frame and of an RGB image", {

  testthat::expect_identical(is.na(HOG(matrix(NaN, 9, 9), 3, 4)), rep(c(TRUE, FALSE, FALSE, FALSE), 9))

  set.seed(3)
  m = random_image(12, 12)
  m[2, 3] = NA
  testthat::expect_identical(HOG(as.data.frame(m)), HOG(m))

  rgb = array(m, c(12, 12, 3))
  testthat::expect_equal(is.na(HOG(rgb)), is.na(HOG(m)))
})


# average_hash(), phash() and dhash()
#------------------------------------

testthat::test_that("the hash functions accept a data frame", {

  set.seed(4)
  m = random_image(64, 48)
  df = as.data.frame(m)

  for (MODE in c('hash', 'binary')) {

    for (resize in c('nearest', 'bilinear')) {

      testthat::expect_identical(average_hash(df, 8, MODE, resize), average_hash(m, 8, MODE, resize))
      testthat::expect_identical(dhash(df, 8, MODE, resize), dhash(m, 8, MODE, resize))
      testthat::expect_identical(phash(df, 8, 4, MODE, resize), phash(m, 8, 4, MODE, resize))
    }
  }
})


testthat::test_that("an invalid MODE is an error that names the valid values", {

  m = matrix(as.double(1:4096), 64, 64)

  for (MODE in c('x', 'HASH', '')) {

    testthat::expect_error(average_hash(m, MODE = MODE), "'hash', 'binary'")
    testthat::expect_error(phash(m, MODE = MODE), "'hash', 'binary'")
    testthat::expect_error(dhash(m, MODE = MODE), "'hash', 'binary'")
  }
})


testthat::test_that("phash() equals the discrete cosine transform in base R", {

  set.seed(5)

  for (hash_size in c(1, 2, 3, 8)) {

    for (highfreq_factor in if (hash_size == 1) c(2, 4) else c(1, 2, 4)) {

      n = hash_size * highfreq_factor

      for (resize in c('nearest', 'bilinear')) {

        m = random_image(64, 48)
        low = ref_low_freq(resizeImage(m, n, n, method = resize), hash_size)

        testthat::expect_equal(as.vector(phash(m, hash_size, highfreq_factor, 'binary', resize)), as.numeric(t(low > median(low))))
      }
    }
  }
})


# folders of images
#------------------

testthat::test_that("HOG_apply() and hash_apply() read folders with gray, RGB and RGBA images of every type", {

  set.seed(6)
  gray = random_image(40, 36) / 255
  rgb = array(random_image(40, 36 * 3) / 255, c(40, 36, 3))
  alpha = random_image(40, 36) / 255

  path = new_folder()
  on.exit(unlink(path, recursive = TRUE))

  png::writePNG(gray, paste0(path, 'a.png'))
  png::writePNG(rgb, paste0(path, 'b.PNG'))
  png::writePNG(array(c(rgb, alpha), c(40, 36, 4)), paste0(path, 'c.Png'))
  png::writePNG(array(c(gray, alpha), c(40, 36, 2)), paste0(path, 'd.png'))
  jpeg::writeJPEG(gray, paste0(path, 'e.JPG'))
  jpeg::writeJPEG(rgb, paste0(path, 'f.jpeg'))
  tiff::writeTIFF(gray, paste0(path, 'g.TIFF'))
  tiff::writeTIFF(rgb, paste0(path, 'h.tif'))

  files = list.files(path)

  images = lapply(files, function(x) {

    f = paste0(path, x)
    type = tolower(tools::file_ext(x))
    img = if (type == 'png') png::readPNG(f) else if (type %in% c('jpg', 'jpeg')) jpeg::readJPEG(f) else tiff::readTIFF(f)
    if (length(dim(img)) == 2) return(img)
    if (dim(img)[3] == 2) return(img[, , 1])
    rgb_2gray(img[, , 1:3])
  })

  res = quiet(HOG_apply(path))

  testthat::expect_identical(res$files, files)
  testthat::expect_equal(res$hog, t(sapply(images, HOG)))

  for (method in c('phash', 'average_hash', 'dhash')) {

    res = quiet(hash_apply(path, hash_size = 8, highfreq_factor = 3, method = method, mode = 'hash'))
    one = list(phash = function(x) phash(x, 8, 3), average_hash = average_hash, dhash = dhash)[[method]]

    testthat::expect_identical(res$files, files)
    testthat::expect_identical(as.vector(res$hash), sapply(images, one))
  }
})


testthat::test_that("the type of a file is the type of its content", {

  set.seed(7)
  gray = random_image(20, 20) / 255
  rgb = array(gray, c(20, 20, 3))

  path = new_folder()
  on.exit(unlink(path, recursive = TRUE))

  png::writePNG(rgb, paste0(path, 'a.png'))
  png::writePNG(rgb, paste0(path, 'b.jpg'))
  png::writePNG(rgb, paste0(path, 'c'))

  res = quiet(HOG_apply(path))

  testthat::expect_identical(res$files, c('a.png', 'b.jpg', 'c'))
  testthat::expect_identical(res$hog[2, ], res$hog[1, ])
  testthat::expect_identical(res$hog[3, ], res$hog[1, ])
})


testthat::test_that("a folder that can not be used gives a clear error", {

  path = new_folder()
  on.exit(unlink(path, recursive = TRUE))

  both = function(pattern) {

    testthat::expect_error(quiet(HOG_apply(path)), pattern)
    testthat::expect_error(quiet(hash_apply(path, hash_size = 4)), pattern)
  }

  both('supported image types')                            # an empty folder

  png::writePNG(matrix(0.5, 20, 20), paste0(path, 'a.png'))
  png::writePNG(matrix(0.5, 20, 21), paste0(path, 'b.png'))
  both('same size.*b.png')

  unlink(paste0(path, 'b.png'))
  writeLines('text', paste0(path, 'notes.txt'))
  both('notes.txt')

  unlink(paste0(path, 'notes.txt'))
  dir.create(paste0(path, 'sub'))
  both('sub')

  unlink(paste0(path, 'sub'), recursive = TRUE)
  file.create(paste0(path, 'empty.png'))
  both('empty.png')
})


# speed
#------

testthat::test_that("phash computes the cosines once per image", {

  testthat::skip_on_cran()

  set.seed(8)
  images = lapply(1:100, function(i) random_image(64, 64))
  arr = as_array(images)
  D = outer(0:63, 0:63, function(k, i) cos(pi / 64 * (i + 0.5) * k))

  elapsed = function(f) min(replicate(3, system.time(f())[['elapsed']]))

  # the size of the transform is 64 x 64 pixels, the reference are the same transforms as matrix products in R

  in_r = elapsed(function() for (m in images) D %*% m %*% t(D))

  testthat::expect_lt(elapsed(function() quiet(hash_apply(arr, hash_size = 8, highfreq_factor = 8, method = 'phash'))) / in_r, 5)
})


# The next tests are the last ones, because the former code ended the R session here
#-----------------------------------------------------------------------------------

testthat::test_that("HOG_apply() with missing values equals HOG() of each image, with 1 and with 2 threads", {

  set.seed(9)
  images = lapply(1:12, function(i) random_image(10, 14))
  images[[2]][3, 5] = NaN
  images[[4]][10, 14] = NA
  images[[5]][1, 1] = Inf
  images[[7]][] = NaN
  images[[9]] = images[[8]]

  one = t(sapply(images, HOG))

  for (threads in 1:2) {

    for (res in list(quiet(HOG_apply(as_rows(images), rows = 10, columns = 14, threads = threads)),
                     quiet(HOG_apply(as.data.frame(as_rows(images)), rows = 10, columns = 14, threads = threads)),
                     quiet(HOG_apply(as_array(images), threads = threads)))) {

      testthat::expect_identical(is.na(res), is.na(one))
      testthat::expect_identical(res[!is.na(res)], one[!is.na(one)])
    }
  }
})


testthat::test_that("an image that HOG_apply() can not compute is an error of R, with 1 and with 2 threads", {

  x = matrix(as.double(1:500), 5, 100)

  for (threads in 1:2) testthat::expect_error(quiet(HOG_apply(x, rows = -10, columns = -10, threads = threads)), 'image 1 ')
})
