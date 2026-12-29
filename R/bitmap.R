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
                             compression = c("none", "byterun1")) {
  stopifnot(is.matrix(data), is.integer(data))
  pal <- if (!is.null(palette)) {
    palette
  } else if (identical(as.character(mode), "direct")) {
    NULL
  } else {
    default_wb_palette(depth)
  }
  if (is.numeric(compression)) {
    compression <- ifelse(as.integer(compression) == 1L, "byterun1", "none")
  }
  compression <- match.arg(compression)
  compression <- match.arg(compression)
  structure(
    data,
    depth        = as.integer(depth),
    mode         = as.character(mode),
    palette      = pal,
    pixel_aspect = as.numeric(pixel_aspect),
    plane_pick   = as.integer(plane_pick),
    plane_on_off = as.integer(plane_on_off),
    compression  = compression,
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
  
  n <- 2L^min(as.integer(depth), 8L)
  if (n <= length(wb_colors)) {
    wb_colors[seq_len(n)]
  } else {
    grDevices::colorRampPalette(wb_colors)(n)
  }
}

#' Slice rectangular sub-regions from an Amiga bitmap
#'
#' Extracts one or more rectangular sub-bitmaps (such as individual font glyphs
#' or sprite frames) from an \code{amiga_bitmap} matrix while preserving its
#' class, bit depth, palette, and pixel aspect ratio.
#'
#' @param x An \code{amiga_bitmap} object.
#' @param x_offset Integer vector of 0-based horizontal starting offsets in pixels.
#' @param width Integer vector of slice widths in pixels.
#' @param y_offset Integer vector of 0-based vertical starting offsets in pixels.
#'   Defaults to \code{0L}.
#' @param height Integer vector of slice heights in pixels. Defaults to
#'   \code{nrow(x)}.
#' @param names Optional character vector of names assigned to the returned list.
#'
#' @return A \code{list} of \code{amiga_bitmap} matrices.
#' @export
slice_amiga_bitmap <- function(x, x_offset, width, y_offset = 0L, height = nrow(x), names = NULL) {
  if (!inherits(x, "amiga_bitmap")) {
    stop("`x` must be an 'amiga_bitmap' object.", call. = FALSE)
  }
  n <- max(length(x_offset), length(width), length(y_offset), length(height))
  x_offset <- rep_len(as.integer(x_offset), n)
  width <- rep_len(as.integer(width), n)
  y_offset <- rep_len(as.integer(y_offset), n)
  height <- rep_len(as.integer(height), n)
  
  if (any(x_offset < 0L | width < 0L | x_offset + width > ncol(x))) {
    stop("Horizontal slice bounds exceed bitmap width.", call. = FALSE)
  }
  if (any(y_offset < 0L | height < 0L | y_offset + height > nrow(x))) {
    stop("Vertical slice bounds exceed bitmap height.", call. = FALSE)
  }
  
  attrs <- attributes(x)
  attrs$dim <- NULL
  attrs$dimnames <- NULL
  
  out <- lapply(seq_len(n), function(i) {
    rows <- if (height[i] == 0L) integer(0) else seq.int(y_offset[i] + 1L, y_offset[i] + height[i])
    cols <- if (width[i] == 0L) integer(0) else seq.int(x_offset[i] + 1L, x_offset[i] + width[i])
    sub_mat <- x[rows, cols, drop = FALSE]
    attributes(sub_mat) <- c(list(dim = dim(sub_mat)), attrs)
    sub_mat
  })
  
  if (!is.null(names)) names(out) <- names
  out
}
