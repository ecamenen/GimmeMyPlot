#' Save a plot to a file
#'
#' Save a plot to an image file using a graphics device.
#' The output dimensions and resolution can be specified.
#'
#' @param f Plot object to save.
#' @param filename Character string specifying the output file name.
#'  Defaults to `"plot.tiff"`.
#' @param width Integer value specifying the output image width in pixels.
#' @param height Integer value specifying the output image height in pixels.
#' @param res Integer value specifying the resolution in dots per inch (DPI).
#' @param type Character string specifying the graphics device to use.
#'  Must correspond to an available graphics device function, such as
#'  `"tiff"`, `"png"`, `"jpeg"` or `"pdf"`. Defaults to `"tiff"`.
#'
#' @return No return value. The plot is saved to the specified file.
#'
#' @export
save_plot <- function(
        f,
        filename = "plot.tiff",
        width = 2000,
        height = 2000,
        res = 300,
        type = "tiff"
    ) {
    get(type)(
        filename,
        units = "px",
        width = width,
        height = height,
        res = res
    )
    plot(f)
    dev.off()
}
