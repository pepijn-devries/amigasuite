#TODO also add plot routines for amiga_iff and other amiga_raw objects

#' @export
plot.amiga_bitmap <- function(x, asp = attr(x, "pixel_aspect") %||% 1.0,
                              interpolate = FALSE, ...) {
  op <- graphics::par(mar = c(0, 0, 0, 0))
  on.exit(graphics::par(op), add = TRUE)
  graphics::plot.new()
  graphics::plot.window(
    xlim = c(0, ncol(x)),
    ylim = c(0, nrow(x)),
    asp  = asp
  )
  graphics::rasterImage(
    grDevices::as.raster(x), 0, 0, ncol(x), nrow(x),
    interpolate = interpolate, ...
  )
  invisible(x)
}