#' Coerce an Object to an AmigaBASIC Shape
#'
#' Converts an `amiga_bitmap` (or any object coercible via [as_amiga_bitmap()],
#' such as a matrix or `raster`) into a binary AmigaBASIC object file
#' (`file_type = "amiga-basic-shape"`). AmigaBASIC shapes store either a
#' hardware Virtual Sprite (`"vsprite"`) or a Blitter Object (`"bob"`) for use
#' with the AmigaBASIC `OBJECT.SHAPE` statement.
#'
#' @param x An `amiga_bitmap` object, or an object coercible via
#'   [as_amiga_bitmap()].
#' @param type Character string specifying the AmigaBASIC shape type: either
#'   `"bob"` (Blitter Object, default) or `"vsprite"` (hardware Virtual Sprite).
#'   Hardware VSprites must have a width of 16 pixels and a depth of 2 or 4
#'   bitplanes.
#' @param overlay Logical value indicating whether the shape is drawn in
#'   overlay mode (`0x0008` flag bit). Defaults to `FALSE`.
#' @param save_back Logical value indicating whether the background behind the
#'   shape should be preserved (`0x0010` flag bit). Defaults to `TRUE`.
#' @param plane_pick Optional integer bitmask specifying which bitplanes receive
#'   bitmap data. Defaults to `NULL`, which uses the `plane_pick` attribute of
#'   `x` if non-zero, or `(2^depth) - 1` otherwise.
#' @param plane_on_off Optional integer bitmask specifying the default state of
#'   bitplanes excluded by `plane_pick`. Defaults to `NULL`, which uses the
#'   `plane_on_off` attribute of `x` or `0L`.
#' @param palette Optional character vector of RGB4 hex colours (for example,
#'   `c("#000000", "#FF0000", "#00FF00", "#0000FF")`) used when `type = "vsprite"`.
#'   Defaults to `NULL`, which extracts the palette from `x` or generates a
#'   default greyscale palette of length `2^depth`.
#' @param ... Additional arguments passed to [as_amiga_bitmap()] when `x` is
#'   not already an `amiga_bitmap`.
#'
#' @returns An `amiga_raw` object with `file_type = "amiga-basic-shape"`.
#' @seealso [as_amiga_bitmap()], [read_amiga_raw()], [write_amiga_raw()]
#' @examples
#' mat <- matrix(c(
#'   "#000000", "#888888", "#888888", "#000000",
#'   "#888888", "#FFFFFF", "#FFFFFF", "#888888",
#'   "#888888", "#FFFFFF", "#FFFFFF", "#888888",
#'   "#000000", "#888888", "#888888", "#000000"
#' ), nrow = 4, ncol = 4, byrow = TRUE)
#'
#' bmp <- as_amiga_bitmap(mat, depth = 2L)
#' bob <- as_amiga_basic_shape(bmp, type = "bob")
#' print(bob)
#' @export
as_amiga_basic_shape <- function(x, ...) {
  UseMethod("as_amiga_basic_shape")
}

#' @rdname as_amiga_basic_shape
#' @export
as_amiga_basic_shape.default <- function(x,
                                         type = c("bob", "vsprite"),
                                         overlay = FALSE,
                                         save_back = TRUE,
                                         plane_pick = NULL,
                                         plane_on_off = NULL,
                                         palette = NULL,
                                         ...) {
  bmp <- as_amiga_bitmap(x, ...)
  as_amiga_basic_shape.amiga_bitmap(
    bmp,
    type = type,
    overlay = overlay,
    save_back = save_back,
    plane_pick = plane_pick,
    plane_on_off = plane_on_off,
    palette = palette
  )
}

#' @rdname as_amiga_basic_shape
#' @export
as_amiga_basic_shape.amiga_bitmap <- function(x,
                                              type = c("bob", "vsprite"),
                                              overlay = FALSE,
                                              save_back = TRUE,
                                              plane_pick = NULL,
                                              plane_on_off = NULL,
                                              palette = NULL,
                                              ...) {
  type <- match.arg(type)
  dims <- dim(x)
  height <- as.integer(dims[1L])
  width <- as.integer(dims[2L])
  depth <- as.integer(attr(x, "depth") %||% 1L)
  
  if (height < 1L || width < 1L) {
    stop("Bitmap dimensions must be at least 1x1 pixels.", call. = FALSE)
  }
  if (depth < 1L || depth > 8L) {
    stop("Bitmap depth must be between 1 and 8 bitplanes.", call. = FALSE)
  }
  
  is_vsprite <- identical(type, "vsprite")
  if (is_vsprite) {
    if (width != 16L) {
      stop("Hardware VSprites must have a width of exactly 16 pixels.", call. = FALSE)
    }
    if (!depth %in% c(2L, 4L)) {
      stop("Hardware VSprites must have a depth of 2 or 4 bitplanes.", call. = FALSE)
    }
  }
  
  # Resolve PlanePick and PlaneOnOff defaults
  if (is.null(plane_pick)) {
    attr_pick <- attr(x, "plane_pick")
    plane_pick <- if (!is.null(attr_pick) && attr_pick > 0L) {
      as.integer(attr_pick)
    } else {
      as.integer((2L^depth) - 1L)
    }
  } else {
    plane_pick <- as.integer(plane_pick)
  }
  
  if (is.null(plane_on_off)) {
    attr_on_off <- attr(x, "plane_on_off")
    plane_on_off <- if (!is.null(attr_on_off)) as.integer(attr_on_off) else 0L
  } else {
    plane_on_off <- as.integer(plane_on_off)
  }
  
  # Assemble Flags word: bit 0 = fVSprite (1), bit 3 = Overlay (8), bit 4 = SaveBack (16)
  flags_val <- 0L
  if (is_vsprite) flags_val <- bitwOr(flags_val, 1L)
  if (isTRUE(overlay)) flags_val <- bitwOr(flags_val, 8L)
  if (isTRUE(save_back)) flags_val <- bitwOr(flags_val, 16L)
  
  # Encode 26-byte shape header
  header_raw <- c(
    cpp_encode_chunk(0L, "uint32", 4, context = NULL),          # Reserved1
    cpp_encode_chunk(0L, "uint32", 4, context = NULL),          # Reserved2
    cpp_encode_chunk(depth, "uint32", 4, context = NULL),       # Depth
    cpp_encode_chunk(width, "uint32", 4, context = NULL),       # Width
    cpp_encode_chunk(height, "uint32", 4, context = NULL),      # Height
    cpp_encode_chunk(flags_val, "uint16", 2, context = NULL),   # Flags
    cpp_encode_chunk(plane_pick, "uint16", 2, context = NULL),  # PlanePick
    cpp_encode_chunk(plane_on_off, "uint16", 2, context = NULL) # PlaneOnOff
  )

  # Ensure bitmap attributes match shape header before encoding planar data
  bmp_norm <- x
  attr(bmp_norm, "depth") <- depth
  attr(bmp_norm, "layout") <- "sequential"
  attr(bmp_norm, "compression") <- "none"
  attr(bmp_norm, "plane_pick") <- plane_pick
  attr(bmp_norm, "plane_on_off") <- plane_on_off
  
  bitmap_raw <- cpp_encode_chunk(
    bmp_norm,
    "amiga_bitmap",
    NA_real_,
    context = list(layout = "sequential", compression = "none")
  )
  
  if (is_vsprite) {
    n_cols <- 2L^depth
    pal <- palette %||% attr(x, "palette")
    if (is.null(pal) || length(pal) == 0L) {
      shades <- round(seq(0, 255, length.out = n_cols))
      pal <- grDevices::rgb(shades, shades, shades, maxColorValue = 255)
    }
    if (length(pal) < n_cols) {
      pal <- c(pal, rep("#000000", n_cols - length(pal)))
    } else if (length(pal) > n_cols) {
      pal <- pal[seq_len(n_cols)]
    }
    palette_raw <- cpp_encode_chunk(pal, "palette0", NA_real_, context = NULL)
    full_raw <- c(header_raw, bitmap_raw, palette_raw)
  } else {
    full_raw <- c(header_raw, bitmap_raw)
  }
  
  new_amiga_raw(full_raw, file_type = "amiga-basic-shape")
}
