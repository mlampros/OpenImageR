
#' This function writes 2- or 3-dimensional image (where the third dimension is equal to 3) data to a file
#'
#' This function writes 2- or 3-dimensional image (where the third dimension is equal to 3) data to a file. Supported types are .png, .jpeg, .jpg, .tiff (or .tif, .TIFF, .TIF)
#'
#' @param data a 2- or 3-dimensional object (matrix, data frame or array where the third dimension is equal to 3)
#' @param file_name a string specifying the name of the new file
#' @param ... further arguments for the writePNG, writeJPEG and writeTIFF functions
#' @return a saved image file
#' @details
#' This function takes as input a matrix, data frame or array and saves the data in one of the supported image types ( .png, .jpeg, .jpg, .tiff ).
#' Extension types similar to .tiff such as .tif, .TIFF, .TIF are also supported
#'
#' The pixel values can be in the range 0 to 1 (as returned by \emph{readImage()}) or in the range 0 to 255 (as returned by \emph{resizeImage()}). If the maximum of
#' the image is at most 1.0, then the range is taken as 0 to 1, otherwise as 0 to 255 and the values are divided by 255.0 before they are saved. Values outside of
#' these ranges give an error, \emph{NormalizeObject()} brings them to the range 0 to 1.
#'
#' @importFrom png writePNG
#' @importFrom jpeg writeJPEG
#' @importFrom tiff writeTIFF
#'
#' @export
#' @examples
#'
#' # path = system.file("tmp_images", "1.png", package = "OpenImageR")
#'
#' # im = readImage(path)
#'
#' # writeImage(im, 'new_image.jpeg')
#'


writeImage = function(data, file_name, ...) {

  if (inherits(data, 'data.frame')) data = as.matrix(data)
  if (!inherits(data, c('matrix', 'array'))) stop('supported image data are matrix, data frame, array')
  if (!inherits(file_name, "character")) stop("The file_name should be a character string. For instance, '/home/my_image.png'")

  flag_type = strsplit(file_name, '[.]')[[1]]
  flag_type = flag_type[length(flag_type)]

  if (flag_type %in% c("png", "jpg", "jpeg", "tiff", "tif", "TIFF", "TIF")) data = pixels_0_1(data)

  if (flag_type == "png") {

    png::writePNG(data, target = file_name, ...)
  }
  else if (flag_type == "jpg" || flag_type == "jpeg") {

    jpeg::writeJPEG(data, target = file_name, ...)
  }
  else if (flag_type %in% c("tiff", "tif", "TIFF", "TIF")) {

    tiff::writeTIFF(data, where = file_name, ...)
  }
  else {

    stop('supported image types are .png, .jpeg, .jpg, .tiff (or .tif, .TIFF, .TIF)')
  }
}


# writePNG(), writeJPEG() and writeTIFF() expect values between 0 and 1, bigger values give a wrong image without an error.
# Rounding errors (a value slightly below 0 or above 1) are cut off, they do not change the range of the image

pixels_0_1 = function(data, tol = 1e-6) {

  if (!is.numeric(data) || inherits(data, 'nativeRaster')) return(data)

  rng = suppressWarnings(range(data, na.rm = TRUE))

  if (rng[1] < -tol || rng[2] > 255.0 + tol) {
    stop(sprintf("The pixel values should be in the range 0 to 1 or 0 to 255, but they are between %s and %s. The 'NormalizeObject()' function returns values between 0 and 1.",
                 format(rng[1], digits = 4), format(rng[2], digits = 4)), call. = FALSE)
  }

  if (rng[2] > 1.0 + tol) data = data / 255.0

  data[!is.na(data) & data < 0.0] = 0.0
  data[!is.na(data) & data > 1.0] = 1.0
  data
}
