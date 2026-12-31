#TODO also add as.raster routines for amiga_iff and other amiga_raw objects
#TODO also add plot routines for amiga_iff and other amiga_raw objects

#' Coerce `amiga_bitmap` to a Raster Object
#' 
#' Converts an `amiga_bitmap` object into a `grDevices` representation
#' of bitmap images.
#' @param x An `amiga_bitmap` object.
#' @param ... Ignored.
#' @importFrom grDevices as.raster
#' @export
as.raster.amiga_bitmap <- function(x, ...) {
  mode <- attr(x, "mode") %||% "indexed"
  pal  <- attr(x, "palette")
  if (identical(mode, "ehb") && length(pal) <= 32L) {
    rgb_p <- grDevices::col2rgb(pal)
    ehb_half <- sprintf("#%02X%02X%02X", bitwShiftR(rgb_p[1L, ], 1L), bitwShiftR(rgb_p[2L, ], 1L), bitwShiftR(rgb_p[3L, ], 1L))
    pal <- c(pal, ehb_half)
  }
  cols <- switch(mode,
                 ham6 = , ham8 = sprintf("#%06X", cpp_resolve_ham_rgb(x, attr(x, "depth"), pal)),
                 direct = sprintf("#%06X", as.integer(x)),
                 pal[pmin(pmax(as.integer(x) + 1L, 1L), length(pal))]
  )
  grDevices::as.raster(matrix(cols, nrow = nrow(x), ncol = ncol(x)))
}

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