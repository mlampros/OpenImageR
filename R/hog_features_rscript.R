
#' calculate the HOG (Histogram of oriented gradients) for an image
#'
#'
#' The function is a modification of the 'findHOGFeatures' function of the SimpleCV package [ please consult the COPYRIGHT file ]
#' The function takes either an RGB (it will be converted to gray) or a gray image and returns a vector of the HOG descriptors.
#' The main purpose of the function is to create a vector of features, which can be used in classification tasks.
#'
#' @param image matrix or 3-dimensional array where the third dimension is equal to 3
#' @param cells the number of divisions ( cells )
#' @param orientations number of orientation bins
#' @return a numeric vector
#' @details
#' This function takes either a matrix, a data frame or a 3-dimensional array (where the third dimension is equal to 3) and returns a vector with the HOG-descriptors (histogram of oriented gradients).
#'
#' A missing pixel (NA, NaN) gives a missing value in the first orientation of each cell that includes the pixel or one of its (up to 8) neighbours. The other orientations of these
#' cells do not include the missing gradients, and all other cells are not affected. An infinite pixel gives missing or infinite values in the same cells.
#' @export
#' @examples
#'
#' \dontrun{
#'
#' path = system.file("tmp_images", "1.png", package = "OpenImageR")
#'
#' image = readImage(path)
#'
#' res = HOG(image, cells = 3, orientations = 6)
#' }


HOG = function(image, cells = 3, orientations = 6) {

  if (inherits(image, 'data.frame')) image = as.matrix(image)

  if (inherits(image, 'matrix')) {

    res = hog_cpp(image, n_divs = cells, n_bins = orientations)
  }
  else if (all(c(inherits(image, 'array'), !is.na(dim(image)[3]), dim(image)[3] == 3))) {

    image = rgb_2gray(image)
    res = hog_cpp(image, n_divs = cells, n_bins = orientations)
  }
  else {

    stop('valid types of input are matrix, data frame and 3-dimensional array where the third dimension is equal to 3')
  }

  return(as.vector(res))
}



#' secondary function for HOG_apply
#'
#' @importFrom png readPNG
#' @importFrom jpeg readJPEG
#' @importFrom tiff readTIFF
#'
#' @keywords internal


func_transform = function(image, folder_path, flag_type, RGB_2gray = F) {

  if (flag_type == "png") {

    img = png::readPNG(paste(folder_path, image, sep = ""))}

  else if (flag_type == "jpg" || flag_type == "jpeg") {

    img = jpeg::readJPEG(paste(folder_path, image, sep = ""))}

  else if (flag_type %in% c("tiff", "tif", "TIFF", "TIF")) {

    img = tiff::readTIFF(paste(folder_path, image, sep = ""))}

  else {

    stop('supported image types are .png, .jpeg, .jpg, .tiff (or .tif, .TIFF, .TIF)')
  }

  if (RGB_2gray) {

    if (length(dim(img)) == 3) {

      channels = dim(img)[3]                                                     # the last of 2 or 4 channels is the transparency (a .jpeg has none, its 4 channels are CMYK)

      if (channels <= 2) {

        img = matrix(img[, , 1], nrow(img), ncol(img))}

      else {

        if (channels == 4 && !flag_type %in% c('jpg', 'jpeg')) img = img[, , 1:3, drop = FALSE]

        img = rgb_2gray(img)
      }
    }
  }

  return(img)
}



# type of an image file ('png', 'jpg' or 'tiff'), based on its first two bytes (NA if it is not one of them)


image_file_type = function(path) {

  if (dir.exists(path)) return(NA_character_)

  first_bytes = paste(as.character(readBin(path, what = 'raw', n = 2)), collapse = '')

  switch(first_bytes, '8950' = 'png', 'ffd8' = 'jpg', '4949' = , '4d4d' = 'tiff', NA_character_)
}



# read the images of a folder as gray images to an array (secondary function for HOG_apply and hash_apply)


read_image_folder = function(folder_path, files) {

  if (!any(tolower(tools::file_ext(files)) %in% c('png', 'jpg', 'jpeg', 'tiff', 'tif'))) stop('supported image types are .png, .jpeg, .jpg, .tiff (or .tif), in upper or lower case')

  types = vapply(paste0(folder_path, files), image_file_type, character(1), USE.NAMES = FALSE)

  if (anyNA(types)) stop(paste0("these files of the folder are not .png, .jpeg or .tiff images: ", paste(files[is.na(types)], collapse = ', ')))

  images = lapply(seq_along(files), function(i) func_transform(files[i], folder_path, types[i], TRUE))

  same_size = vapply(images, function(img) identical(dim(img), dim(images[[1]])), logical(1))

  if (!all(same_size)) stop(paste0("all images of the folder must have the same size, these files differ from '", files[1], "': ", paste(files[!same_size], collapse = ', ')))

  return(list_2array_convert(images))
}




#' calculate the HOG (Histogram of oriented gradients) for a matrix, array or a folder of images
#'
#' @param object a matrix, a data frame, a 3-dimensional array (where the third dimension is equal to 3) or a path to a folder of files (images)
#' @param cells the number of divisions ( cells )
#' @param orientations number of orientation bins
#' @param rows a value specifying the number of rows of each image-row of the matrix (required if object is a matrix)
#' @param columns a value specifying the number of columns of each image-row of the matrix (required if object is a matrix)
#' @param threads the number of parallel cores to use
#' @return If the input is a matrix, data frame or array it returns a matrix of the hog descriptors. If the input is a path to a folder it returns a list of length 2,
#' the 1st sublist is a vector with the names of the image files (the order of the files in the vector corresponds to the order of the rows of the output matrix),
#' the 2nd sublist is the matrix of the hog descriptors.
#' @details
#' This function takes as input either a matrix, a data frame, a 3-dimensional array (where the third dimension is equal to 3) or a character path to a folder of files (images). It returns the HOG-descriptors
#' (histogram of oriented gradients) for each row (if matrix or data frame), for each array-slice (if array) or for each file (if path to a folder of images).
#'
#' A folder can include gray, RGB and RGBA images (the transparency is ignored) of type .png, .jpeg, .jpg, .tiff or .tif, in upper or lower case. All images of the folder must have the same size.
#'
#' A missing pixel (NA, NaN) gives a missing value in the first orientation of each cell that includes the pixel or one of its (up to 8) neighbours. The other orientations of these
#' cells do not include the missing gradients, and all other cells are not affected. An infinite pixel gives missing or infinite values in the same cells.
#' @export
#' @examples
#'
#' \dontrun{
#'
#' MATR = matrix(runif(75), ncol = 25, nrow = 5)
#'
#' res = HOG_apply(MATR, cells = 3, orientations = 5, rows = 5, columns = 5, threads = 1)
#'
#'
#' ARRAY = array(5, dim = c(10, 10, 3))
#'
#' res = HOG_apply(ARRAY, cells = 3, orientations = 6, threads = 1)
#'
#'
#' FOLDER_path = paste0(system.file("tmp_images", "same_type", package = "OpenImageR"), '/')
#'
#' res = HOG_apply(FOLDER_path, cells = 3, orientations = 6, threads = 1)
#' }


HOG_apply = function(object, cells = 3, orientations = 6, rows = NULL, columns = NULL, threads = 1) {

  if (threads < 1) stop('threads should be at least 1')
  if (inherits(object, 'matrix') && (is.null(columns) || is.null(rows))) stop('give number of rows and columns of the matrix')
  if (cells < 1 || orientations < 1) stop("The 'cells' and 'orientations' arguments should be greater than 0")
  if (inherits(object, 'data.frame')) object = as.matrix(object)

  try_err_files = inherits(tryCatch(normalizePath(object, mustWork = T), error = function(e) e), "error")

  start = Sys.time()

  if (inherits(object, "character") && try_err_files == F) {

    str_SPL = strsplit(object, "")[[1]]

    if (!str_SPL[nchar(object)] %in% c("/", "\\")) stop('the folder path should end in slash')

    lst_files = list.files(object)

    conv_to_array = read_image_folder(object, lst_files)

    tmp_out = HOG_array(conv_to_array, n_divs = cells, n_bins = orientations, threads = threads)

    out = list(files = lst_files, hog = tmp_out)}

  else if (inherits(object, 'matrix') && try_err_files == T) {

    if (length(object[1, ]) != columns * rows) stop('rows * columns must be equal to the length of each row')

    out = HOG_matrix(object, columns, rows, n_divs = cells, n_bins = orientations, threads = threads)}

  else if (inherits(object, 'array') && try_err_files == T) {

    out = HOG_array(object, n_divs = cells, n_bins = orientations, threads = threads)}

  else {

    stop('valid object types are matrix, data.frame, array or a character path to folder-of-files (images)')
  }

  end = Sys.time()

  t = end - start

  cat('\n'); cat('time to complete :', t, attributes(t)$units, '\n'); cat('\n');

  return(out)
}



