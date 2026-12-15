#' Create an Amiga Indexed Bitmap Object
#'
#' @param data Integer matrix of color index values (rows = height, cols = width).
#' @param depth Integer bitplane depth.
#' @param mode Character bitmap mode (e.g., `"indexed"`, `"ham6"`, `"ham8"`, `"ehb"`).
#' @param palette Optional character vector of hex colors (e.g., `"#0055AA"`).
#' @param pixel_aspect TODO
#' @param plane_pick Integer bitmask of stored bitplanes (for Intuition `Image`).
#' @param plane_on_off Integer bitmask of static bitplanes (for Intuition `Image`).
#' @param compression TODO
#' @return An S3 object of class `c("amiga_bitmap", "matrix", "array")`.
#' @export
new_amiga_bitmap <- function(data,
                             depth,
                             mode = "indexed",
                             palette = NULL,
                             pixel_aspect = 1.0,
                             plane_pick = 0L,
                             plane_on_off = 0L,
                             compression = 0L) {
  stopifnot(is.matrix(data), is.integer(data))
  structure(
    data,
    depth        = as.integer(depth),
    mode         = as.character(mode),
    palette      = palette %||% default_wb_palette(depth),
    pixel_aspect = as.numeric(pixel_aspect),
    plane_pick   = as.integer(plane_pick),
    plane_on_off = as.integer(plane_on_off),
    compression  = as.integer(compression),
    class        = c("amiga_bitmap", "matrix", "array")
  )
}

#' @export
print.amiga_bitmap <- function(x, ...) {
  cat(sprintf(
    "<amiga_bitmap: %d x %d px, depth %d, mode '%s', aspect %.2f>\n",
    ncol(x), nrow(x), attr(x, "depth"), attr(x, "mode"),
    attr(x, "pixel_aspect") %||% 1.0
  ))
  invisible(x)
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

#' @importFrom grDevices as.raster
#' @export
as.raster.amiga_bitmap <- function(x, ...) {
  mode <- attr(x, "mode") %||% "indexed"
  pal  <- attr(x, "palette")
  cols <- switch(mode,
                 ham6 = , ham8 = sprintf("#%06X", cpp_resolve_ham_rgb(x, attr(x, "depth"), pal)),
                 direct = sprintf("#%06X", as.integer(x)),
                 pal[pmin(pmax(as.integer(x) + 1L, 1L), length(pal))]
  )
  grDevices::as.raster(matrix(cols, nrow = nrow(x), ncol = ncol(x)))
}

#' Default Amiga Workbench Palette #TODO make this system data
#' @param depth Integer bitplane depth.
#' @return Character vector of hex RGB strings.
#' @keywords internal
default_wb_palette <- function(depth) {
  # Standard Workbench 1.x (colors 0-3) + OS 2.x/3.x MagicWB-style top pens (4-7)
  wb_colors <- c(
    "#0055AA", # 0: Workbench Blue (OS 1.x) / Grey in OS 2.0+
    "#FFFFFF", # 1: White
    "#000000", # 2: Black
    "#FF8800", # 3: Orange (OS 1.x) / Blue in OS 2.0+
    "#777777", # 4: Medium Grey
    "#AAAAAA", # 5: Light Grey
    "#AA8866", # 6: Tan
    "#FFAA99"  # 7: Peach
  )
  n <- 2L^as.integer(depth)
  if (n <= length(wb_colors)) {
    wb_colors[seq_len(n)]
  } else {
    grDevices::colorRampPalette(wb_colors)(n)
  }
}
