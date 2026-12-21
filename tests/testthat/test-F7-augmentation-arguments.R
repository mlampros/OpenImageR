
# The crop, rotation, zca-whitening and threshold of Augmentation() have to give the same result as base R and as the
# single functions. If no resize is tested then resiz_method = 'bilinear' is used, which returns an image of the same
# size unchanged.

context('Augmentation and ZCAwhiten arguments')

set.seed(1)
f7_mat = matrix(runif(20 * 14), 20, 14)
f7_arr = array(runif(20 * 14 * 3), dim = c(20, 14, 3))
f7_arr_many = array(runif(20 * 14 * 5), dim = c(20, 14, 5))
f7_lst = list(f7_arr, array(runif(17 * 18 * 3), dim = c(17, 18, 3)))          # images of a different size


# zca-whitening in base R, with the eigenvectors of the covariance matrix of the rows

f7_zca = function(x, k, epsilon) {

  x = sweep(x, 2, colMeans(x))
  e = eigen(tcrossprod(x) / ncol(x), symmetric = TRUE)
  u = e$vectors[, 1:k, drop = FALSE]
  u %*% (t(u) / sqrt(pmax(e$values[1:k], 0) + epsilon)) %*% x
}


#--------------
# crop
#--------------

testthat::test_that("the crop sequences select the same rows and columns as base R and cropImage()", {

  rows = list(1:2, 1:10, 11:20, 2:20, 19:20, 5:9, c(20, 1), c(3, 3, 7), seq(1, 19, 2))
  cols = list(1:2, 1:7, 8:14, 2:14, 13:14, 4:11, c(14, 1), c(2, 2, 5), seq(2, 14, 3))

  for (r in rows) {

    for (cl in cols) {

      testthat::expect_identical( Augmentation(f7_mat, crop_width = r, crop_height = cl, resiz_method = 'bilinear'), f7_mat[r, cl] )
      testthat::expect_identical( Augmentation(f7_mat, crop_width = r, crop_height = cl, resiz_method = 'bilinear'),

                                  cropImage(f7_mat, new_width = r, new_height = cl, type = 'user_defined') )
    }
  }

  testthat::expect_identical( Augmentation(f7_mat, crop_width = 11:20, resiz_method = 'bilinear'), f7_mat[11:20, ] )
  testthat::expect_identical( Augmentation(f7_mat, crop_height = 8:14, resiz_method = 'bilinear'), f7_mat[, 8:14] )
})


testthat::test_that("the crop of arrays, lists and data frames selects the same rows and columns as base R", {

  testthat::expect_equal( Augmentation(f7_arr, crop_width = 12:20, crop_height = 1:13, resiz_method = 'bilinear'), f7_arr[12:20, 1:13, ] )
  testthat::expect_equal( Augmentation(f7_arr_many, crop_width = 12:20, crop_height = 1:13, resiz_method = 'bilinear'), f7_arr_many[12:20, 1:13, ] )

  testthat::expect_equal( Augmentation(f7_lst, crop_width = 8:17, crop_height = 5:14, resiz_method = 'bilinear'),

                          lapply(f7_lst, function(x) x[8:17, 5:14, ]) )

  testthat::expect_equal( Augmentation(as.data.frame(f7_mat), crop_width = 12:20, crop_height = 1:13, resiz_method = 'bilinear'), f7_mat[12:20, 1:13] )
})


testthat::test_that("crop sequences outside of the image give an error that names the argument", {

  for (bad in list(0:5, c(-1, 3), c(0.5, 3), c(3, NA), c(3, NaN), c(3, Inf), c('1', '2'))) {

    testthat::expect_error( Augmentation(f7_mat, crop_width = bad), 'crop_width' )
    testthat::expect_error( Augmentation(f7_mat, crop_height = bad), 'crop_height' )
    testthat::expect_error( Augmentation(f7_arr, crop_width = bad), 'crop_width' )
    testthat::expect_error( Augmentation(f7_lst, crop_height = bad), 'crop_height' )
  }

  testthat::expect_error( Augmentation(f7_mat, crop_width = 12:21), 'crop_width.*20' )
  testthat::expect_error( Augmentation(f7_mat, crop_height = 12:15), 'crop_height.*14' )
  testthat::expect_error( Augmentation(f7_arr, crop_width = 12:21), 'crop_width.*20' )
  testthat::expect_error( Augmentation(f7_lst, crop_width = 12:18), 'crop_width.*17' )             # inside the first image only
  testthat::expect_error( Augmentation(f7_lst, crop_height = 12:15), 'crop_height.*14' )           # inside the second image only
})


#--------------
# rotate_method
#--------------

testthat::test_that("rotate_method is used for the rotation, independent of resiz_method", {

  for (angle in c(1, 30, 45, 200, 359)) {

    for (method in c('nearest', 'bilinear')) {

      ref = rotateImage(f7_mat, angle, method = method, mode = 'same')
      testthat::expect_equal( Augmentation(f7_mat, rotate_angle = angle, rotate_method = method, resiz_method = 'bilinear'), ref )

      small = Augmentation(f7_mat, resiz_width = 12, resiz_height = 9, resiz_method = 'nearest')         # resizeImage() can change the range of the values
      ref = rotateImage(small, angle, method = method, mode = 'same')
      testthat::expect_equal( Augmentation(f7_mat, resiz_width = 12, resiz_height = 9, resiz_method = 'nearest',

                                           rotate_angle = angle, rotate_method = method), ref )
    }
  }

  for (method in c('nearest', 'bilinear')) {

    ref = rotateImage(f7_arr, 30, method = method, mode = 'same')
    testthat::expect_equal( Augmentation(f7_arr, rotate_angle = 30, rotate_method = method, resiz_method = 'bilinear'), ref )
    testthat::expect_equal( Augmentation(list(f7_arr), rotate_angle = 30, rotate_method = method, resiz_method = 'bilinear'), list(ref) )
  }
})


#--------------
# image_thresh
#--------------

testthat::test_that("image_thresh gives 1 above the threshold and 0 otherwise, as image_thresholding()", {

  thresh = 0.5
  x = matrix(c(0, 0.25, thresh - 1e-12, thresh, thresh + 1e-12, 0.75, 1, -1, 2, 255, rep(0.1, 14)), 6, 4)

  res = Augmentation(x, image_thresh = thresh, resiz_method = 'bilinear')
  testthat::expect_equal( res, (x > thresh) * 1 )
  testthat::expect_equal( res, image_thresholding(x, thresh) )

  for (thresh in c(1e-12, 0.1, 0.9, 1, 2)) {

    testthat::expect_equal( Augmentation(f7_mat, image_thresh = thresh, resiz_method = 'bilinear'), image_thresholding(f7_mat, thresh) )
  }

  testthat::expect_equal( Augmentation(f7_mat, image_thresh = 0, resiz_method = 'bilinear'), f7_mat )            # 0 : no threshold
  testthat::expect_equal( Augmentation(f7_mat * 255, image_thresh = 100, resiz_method = 'bilinear'), (f7_mat * 255 > 100) * 1 )
  testthat::expect_equal( Augmentation(f7_arr, image_thresh = 0.3, resiz_method = 'bilinear'), (f7_arr > 0.3) * 1 )
  testthat::expect_equal( Augmentation(f7_lst, image_thresh = 0.3, resiz_method = 'bilinear'), lapply(f7_lst, function(x) (x > 0.3) * 1) )
})


testthat::test_that("a missing pixel stays missing after image_thresh and infinite pixels are compared, as in image_thresholding()", {

  x = f7_mat
  x[3, 4] = NA
  x[5, 6] = NaN
  x[7, 2] = Inf
  x[8, 2] = -Inf

  ref = image_thresholding(x, 0.5)
  res = Augmentation(x, image_thresh = 0.5, resiz_method = 'nearest')          # 'bilinear' would give NaN for an infinite pixel

  testthat::expect_identical( which(is.na(res)), which(is.na(x)) )
  testthat::expect_equal( res[7:8, 2], c(1, 0) )
  testthat::expect_equal( is.na(res[1:18, 1:12]), is.na(ref[1:18, 1:12]) )
  testthat::expect_true( all(res[1:18, 1:12] == ref[1:18, 1:12], na.rm = TRUE) )
})


#----------------------
# number of components
#----------------------

testthat::test_that("ZCAwhiten() accepts 1 to nrow(image) components and equals a base R implementation", {

  for (d in list(c(5, 10), c(10, 5), c(6, 6), c(2, 9), c(9, 2))) {

    x = matrix(runif(prod(d)), d[1], d[2])
    a = array(runif(prod(d) * 3), dim = c(d, 3))

    for (k in unique(c(1, 2, d[1] - 1, d[1]))) {

      # components with an eigenvalue of 0 are not unique: compare with the reference only if none or all of them are used

      rank = min(d[1] - 1, d[2])

      if (k <= rank || k == d[1]) {

        testthat::expect_equal( ZCAwhiten(x, k = k, epsilon = 0.1), f7_zca(x, k, 0.1) )
        testthat::expect_equal( ZCAwhiten(a, k = k, epsilon = 0.1)[,, 2], f7_zca(a[,, 2], k, 0.1) )
      }
      else {

        testthat::expect_equal( dim(ZCAwhiten(x, k = k, epsilon = 0.1)), as.integer(d) )
      }
    }

    for (k in c(0, d[1] + 1, d[1] + 5)) {

      testthat::expect_error( ZCAwhiten(x, k = k, epsilon = 0.1), 'nrow(image)', fixed = TRUE )
      testthat::expect_error( ZCAwhiten(a, k = k, epsilon = 0.1), 'nrow(image)', fixed = TRUE )
    }
  }
})


testthat::test_that("Augmentation() accepts up to as many components as the image has rows before the whitening", {

  x = matrix(runif(50), 10, 5)
  a = array(runif(150), dim = c(10, 5, 3))

  for (k in c(1, 4, 10)) {

    testthat::expect_equal( Augmentation(x, zca_comps = k, zca_epsilon = 0.1, resiz_method = 'bilinear'), f7_zca(x, k, 0.1) )
  }

  testthat::expect_equal( Augmentation(a, zca_comps = 10, zca_epsilon = 0.1, resiz_method = 'bilinear'), ZCAwhiten(a, 10, 0.1) )
  testthat::expect_error( Augmentation(x, zca_comps = 11, zca_epsilon = 0.1), 'less than or equal to 10' )
  testthat::expect_error( Augmentation(a, zca_comps = 11, zca_epsilon = 0.1), 'less than or equal to 10' )

  # the rows after the crop

  ref = f7_zca(x[4:9, ], 6, 0.1)
  testthat::expect_equal( Augmentation(x, crop_width = 4:9, zca_comps = 6, zca_epsilon = 0.1, resiz_method = 'bilinear'), ref )
  testthat::expect_error( Augmentation(x, crop_width = 4:9, zca_comps = 7, zca_epsilon = 0.1), 'less than or equal to 6' )

  # the rows after the resize, also if there are more of them than in the image

  testthat::expect_equal( dim(Augmentation(x, resiz_width = 12, zca_comps = 12, zca_epsilon = 0.1)), c(12L, 5L) )
  testthat::expect_error( Augmentation(x, resiz_width = 12, zca_comps = 13, zca_epsilon = 0.1), 'less than or equal to 12' )

  # list: the image with the fewest rows

  testthat::expect_equal( Augmentation(f7_lst, zca_comps = 17, zca_epsilon = 0.1, resiz_method = 'bilinear'), lapply(f7_lst, ZCAwhiten, k = 17, epsilon = 0.1) )
  testthat::expect_error( Augmentation(f7_lst, zca_comps = 18, zca_epsilon = 0.1), 'less than or equal to 17' )
  testthat::expect_error( Augmentation(rev(f7_lst), zca_comps = 18, zca_epsilon = 0.1), 'less than or equal to 17' )
})


#----------------------
# all steps together
#----------------------

testthat::test_that("all steps together equal the single functions in the documented order", {

  ref = flipImage(f7_mat, mode = 'horizontal')
  ref = cropImage(ref, new_width = 3:20, new_height = 2:14, type = 'user_defined')
  ref = Augmentation(ref, resiz_width = 16, resiz_height = 11, resiz_method = 'nearest')             # resizeImage() can change the range of the values
  ref = translation(ref, shift_rows = 2, shift_cols = -1, padded_value = 0.5)
  ref = rotateImage(ref, 25, method = 'bilinear', mode = 'same')
  ref = ZCAwhiten(ref, k = 16, epsilon = 0.1)
  ref = image_thresholding(ref, 0.2)

  res = Augmentation(f7_mat, flip_mode = 'horizontal', crop_width = 3:20, crop_height = 2:14, resiz_width = 16, resiz_height = 11,

                     resiz_method = 'nearest', shift_rows = 2, shift_cols = -1, rotate_angle = 25, rotate_method = 'bilinear',

                     zca_comps = 16, zca_epsilon = 0.1, image_thresh = 0.2, padded_value = 0.5)

  testthat::expect_equal( res, ref )
  testthat::expect_true( all(c(0, 1) %in% res) )
})
