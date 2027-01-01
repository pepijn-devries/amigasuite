#' Construct an Amiga Audio Sample Object
#'
#' Creates an `amiga_sample` object holding signed 8-bit or 16-bit PCM waveform
#' data (as a 1-column matrix for mono or 2-column matrix for stereo) along with
#' playback rate, loop points, volume, and compression metadata.
#'
#' @param data An integer/numeric vector (mono) or a 1- or 2-column matrix (mono/stereo) of
#'   signed PCM sample values (`-128..127` for 8-bit, `-32768..32767` for
#'   16-bit).
#' @param sample_rate Numeric playback frequency in Hz (default `8363`).
#' @param bit_depth Integer bit depth, either `8L` (default) or `16L`.
#' @param loop Logical indicating whether the sample has an active playback loop.
#' @param loop_start Integer 0-based sample offset where the repeat loop begins.
#' @param loop_length Integer number of samples in the repeat loop.
#' @param volume Numeric playback volume in `0..1` (default `1`).
#' @param compression Character compression scheme (`"none"`, `"fibonacci"`, or
#'   `"exponential"`).
#' @returns An object of class `c("amiga_sample", "matrix", "array")`.
#' @seealso [as_iff()], [read_amiga_raw()]
#' @examples
#' smp <- new_amiga_sample(c(0L, 64L, 127L, 0L, -128L, -64L), sample_rate = 8363)
#' summary(smp)
#' @export
new_amiga_sample <- function(data,
                             sample_rate = 8363,
                             bit_depth = 8L,
                             loop = FALSE,
                             loop_start = 0L,
                             loop_length = 0L,
                             volume = 1,
                             compression = c("none", "fibonacci", "exponential")) {
  compression <- match.arg(compression)
  bit_depth <- as.integer(bit_depth)
  if (!bit_depth %in% c(8L, 16L)) {
    stop("'bit_depth' must be 8 or 16.", call. = FALSE)
  }
  
  if (!is.matrix(data)) {
    data <- matrix(as.integer(data), ncol = 1L)
  } else {
    storage.mode(data) <- "integer"
  }
  if (!ncol(data) %in% c(1L, 2L)) {
    stop("'data' must have 1 (mono) or 2 (stereo) columns.", call. = FALSE)
  }
  
  structure(
    data,
    sample_rate = as.numeric(sample_rate),
    bit_depth   = bit_depth,
    channels    = ncol(data),
    loop        = isTRUE(loop),
    loop_start  = as.integer(loop_start),
    loop_length = as.integer(loop_length),
    volume      = as.numeric(volume),
    compression = compression,
    class       = c("amiga_sample", "matrix", "array")
  )
}

#' @rdname new_amiga_sample
#' @param object An `amiga_sample` object
#' @param ... Ignored
#' @export
summary.amiga_sample <- function(object, ...) {
  rate <- attr(object, "sample_rate") %||% NA_real_
  list(
    frames      = nrow(object),
    channels    = ncol(object),
    bit_depth   = attr(object, "bit_depth") %||% 8L,
    sample_rate = rate,
    duration_s  = if (!is.na(rate) && rate > 0) nrow(object) / rate else NA_real_,
    loop        = isTRUE(attr(object, "loop")),
    loop_start  = attr(object, "loop_start") %||% 0L,
    loop_length = attr(object, "loop_length") %||% 0L,
    volume      = attr(object, "volume") %||% 1,
    compression = attr(object, "compression") %||% "none",
    range       = if (length(object) > 0L) range(object, na.rm = TRUE) else c(NA_integer_, NA_integer_)
  )
}
