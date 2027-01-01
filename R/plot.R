#' Coerce Amiga Objects to a Raster Object
#'
#' Converts an `amiga_bitmap`, `amiga_raw`, `amiga_workbench_icon`,
#' `amiga_animation`, `amiga_iff_anim`, or `amiga_glyphs` object into a
#' `grDevices` `raster` representation.
#'
#' @param x An `amiga_bitmap`, `amiga_raw`, `amiga_workbench_icon`,
#'   `amiga_animation`, `amiga_iff_anim`, or `amiga_glyphs` object.
#' @param ... Additional arguments passed to methods.
#' @returns A `raster` object.
#' @importFrom grDevices as.raster
#' @rdname as.raster-amiga
#' @examples
#' mat <- matrix(c("#0055AA", "#FFFFFF", "#000000", "#FF8800"), 2, 2)
#' bmp <- as_amiga_bitmap(mat, depth = 2L)
#' rst <- as.raster(bmp)
#'
#' ilbm <- read_amiga_raw(system.file("example-files", "logo-32colour.iff", package = "amigasuite"))
#' ilbm_rst <- as.raster(ilbm)
#'
#' anim <- new_amiga_animation(list(bmp, bmp), fps = 25)
#' frame1_rst <- as.raster(anim, frame = 1L)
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

#' @rdname as.raster-amiga
#' @export
as.raster.amiga_raw <- function(x, ...) {
  grDevices::as.raster(as_amiga_bitmap(x, ...))
}

#' @rdname as.raster-amiga
#' @param frame Integer 1-based frame index to extract from an animation
#'   (default `1L`).
#' @export
as.raster.amiga_animation <- function(x, frame = 1L, ...) {
  validate_amiga_animation(x)
  idx <- as.integer(frame)[1L]
  if (is.na(idx) || idx < 1L || idx > length(x)) {
    stop(sprintf("`frame` must be between 1 and %d.", length(x)), call. = FALSE)
  }
  as.raster.amiga_bitmap(x[[idx]], ...)
}

#' @rdname as.raster-amiga
#' @export
as.raster.amiga_iff_anim <- function(x, frame = 1L, ...) {
  as.raster.amiga_animation(as_amiga_animation(x), frame = frame, ...)
}

#' Plot an `amiga_raw` Object
#'
#' Attempts to extract and render an embedded `amiga_bitmap` via
#' [as_amiga_bitmap()], falling back to an embedded `amiga_sample` waveform via
#' [as_amiga_sample()], or plotting the raw byte values (`0..255`) by byte
#' offset as a last resort.
#'
#' @param x An `amiga_raw` object.
#' @param asp Numeric pixel aspect ratio (height-to-width) passed to
#'   [graphics::plot.window()]. Defaults to `attr(x, "pixel_aspect")` or `1.0`.
#' @param interpolate Logical; if `TRUE`, applies linear interpolation when
#'   rendering the raster image via [graphics::rasterImage()].
#' @param ... Additional arguments passed to [as_amiga_bitmap()],
#'   [as_amiga_sample()], or [graphics::plot.default()].
#' @returns Returns `x` invisibly.
#' @rdname plot-amiga
#' @examples
#' mat <- matrix(c("#0055AA", "#FFFFFF", "#000000", "#FF8800"), 2, 2)
#' bmp <- as_amiga_bitmap(mat, depth = 2L)
#' plot(bmp)
#'
#' smp <- new_amiga_sample(c(0L, 64L, 127L, 0L, -128L, -64L), sample_rate = 8363)
#' plot(smp)
#'
#' mod <- read_amiga_raw(system.file("example-files", "mod.intro", package = "amigasuite"))
#' plot(mod)
#' @export
plot.amiga_raw <- function(x, asp = NULL, interpolate = FALSE, ...) {
  asp <- asp %||% attr(bmp, "pixel_aspect") %||% 1.0
  bmp <- tryCatch(as_amiga_bitmap(x, ...), error = function(e) NULL)
  if (inherits(bmp, "amiga_bitmap")) {
    return(plot.amiga_bitmap(bmp, asp = NULL, interpolate = FALSE))
  }
  smp <- tryCatch(as_amiga_sample(x, ...), error = function(e) NULL)
  if (inherits(smp, "amiga_sample")) {
    return(plot.amiga_sample(smp, asp = NULL, interpolate = FALSE))
  }
  bytes <- as.integer(as.raw(x))
  graphics::plot(
    seq_along(bytes) - 1L,
    bytes,
    type = "h",
    xlab = "Byte offset",
    ylab = "Byte value (0-255)",
    main = attr(x, "file_type") %||% class(x)[1L],
    asp  = NULL, interpolate = FALSE,
    ...
  )
  invisible(x)
}

#' @rdname plot-amiga
#' @export
plot.amiga_bitmap <- function(x, asp = attr(x, "pixel_aspect") %||% 1.0,
                              interpolate = FALSE, ...) {
  op <- graphics::par(mar = c(0, 0, 0, 0))
  on.exit(graphics::par(op), add = TRUE)
  graphics::plot.new()
  graphics::plot.window(
    xlim = c(0, ncol(x)),
    ylim = c(0, nrow(x)),
    asp  = asp,
    xaxs = "i",
    yaxs = "i"
  )
  graphics::rasterImage(
    grDevices::as.raster(x), 0, 0, ncol(x), nrow(x),
    interpolate = interpolate, ...
  )
  invisible(x)
}

#' @rdname plot-amiga
#' @export
plot.amiga_sample <- function(x, ...) {
  rate <- attr(x, "sample_rate", exact = TRUE)
  has_rate <- !is.null(rate) && is.finite(rate) && rate > 0
  t_axis <- if (has_rate) (seq_len(nrow(x)) - 1L) / rate else seq_len(nrow(x)) - 1L
  x_lab <- if (has_rate) "Time (s)" else "Sample index"
  n_ch <- ncol(x)
  ch_names <- if (n_ch == 2L) c("Left", "Right") else ""
  
  if (n_ch > 1L) {
    op <- graphics::par(mfrow = c(n_ch, 1L), mar = c(4, 4, 2, 1))
    on.exit(graphics::par(op), add = TRUE)
  }
  
  for (ch in seq_len(n_ch)) {
    graphics::plot(
      t_axis,
      x[, ch],
      type = "l",
      xlab = x_lab,
      ylab = "Amplitude",
      main = ch_names[ch],
      ...
    )
  }
  invisible(x)
}
