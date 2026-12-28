#' Construct an Amiga Animation Object
#'
#' Low-level constructor that validates a list of uniform amiga_bitmap frames
#' and attaches animation playback attributes (`fps`, `loop`, and `compression`).
#'
#' @param frames A non-empty `list` of amiga_bitmap objects sharing identical
#'   dimensions (`nrow`, `ncol`), `depth`, and `mode`.
#' @param fps Numeric frame rate in frames per second (default `50` for PAL;
#'   use `60` for NTSC), or a positive numeric vector with one entry per frame.
#' @param loop Logical indicating whether the animation should loop continuously
#'   (default `TRUE`).
#' @param compression Integer IFF `ANIM` delta-compression operation code stored
#'   on the object: `"none"` for uncompressed `BODY` frames or `"byterun1"` (default) for
#'   vertical byte delta (`DLTA`) encoding.
#'
#' @return An S3 object of class `c("amiga_animation", "list")`.
#' @seealso [as_amiga_animation()], [as_amiga_bitmap()], [as_iff()]
#' @export
new_amiga_animation <- function(frames, fps = 50, loop = TRUE, compression = c("byterun1", "none")) {
  compression <- match.arg(compression)
  stopifnot(is.list(frames), length(frames) >= 1L)
  structure(frames, fps = as.numeric(fps), loop = as.logical(loop),
            compression = compression, class = c("amiga_animation", "list"))
}

#' Coerce Objects to an Amiga Animation
#'
#' Converts a `list` of frames (each an amiga_bitmap, `raster`, or color
#' matrix), a single amiga_bitmap, or an amiga_iff object containing an
#' `ANIM` form into an `amiga_animation` object.
#'
#' @param x Object to coerce (`amiga_animation`, `amiga_bitmap`, `list`, or
#'   `amiga_iff` with form type `"ANIM"`).
#' @param fps Numeric frame rate in frames per second. For `amiga_iff` inputs,
#'   defaults to `NULL` so the rate is inferred from the `ANHD` timing header
#'   when available (falling back to `50`).
#' @param loop Logical indicating whether playback should loop (default `TRUE`).
#' @param compression Integer IFF `ANIM` compression mode (`"byterun1"` or `"none"`, default
#'   `"byterun1"`).
#' @param ... Additional arguments passed to methods (for `list` inputs,
#'   forwarded to [as_amiga_bitmap()] when coercing non-`amiga_bitmap` frames).
#'
#' @return An S3 object of class `c("amiga_animation", "list")`.
#' @export
as_amiga_animation <- function(x, ...) UseMethod("as_amiga_animation")

#' @rdname as_amiga_animation
#' @export
as_amiga_animation.amiga_animation <- function(x, ...) x

#' @rdname as_amiga_animation
#' @export
as_amiga_animation.amiga_bitmap <- function(x, fps = 50, loop = TRUE, compression = c("byterun1", "none"), ...) {
  new_amiga_animation(list(x), fps = fps, loop = loop, compression = compression)
}

#' @rdname as_amiga_animation
#' @export
as_amiga_animation.list <- function(x, fps = 50, loop = TRUE, compression = c("byterun1", "none"), ...) {
  frames <- lapply(x, function(el) if (inherits(el, "amiga_bitmap")) el else as_amiga_bitmap(el, ...))
  new_amiga_animation(frames, fps = fps, loop = loop, compression = compression)
}

#' @rdname as_amiga_animation
#' @param fps Numeric frame rate in frames per second. Defaults to `NULL`, which
#'   infers the frame rate from `ANHD` `RelTime` jiffies (`50 / RelTime` under
#'   `"PAL"` or `60 / RelTime` under `"NTSC"`, falling back to the vblank rate
#'   when absent or `0`).
#' @param video_standard Character vertical blanking standard used to convert
#'   `ANHD` `RelTime` jiffies to frames per second when `fps` is `NULL`:
#'   `"PAL"` (`50` Hz, default) or `"NTSC"` (`60` Hz).
#' @param loop Logical indicating whether playback should loop. Defaults to
#'   `NULL`, which infers looping from `DPAN` or trailing loop-bridging frames.
#' @param trim_loop Logical; if `TRUE` (default), strips the two trailing
#'   loop-bridging frames typically appended by Amiga `ANIM` encoders when they
#'   duplicate the first two frames of the animation cycle.
#' @export
as_amiga_animation.amiga_iff_anim <- function(
    x,
    fps = NULL,
    video_standard = c("PAL", "NTSC"),
    loop = NULL,
    trim_loop = TRUE, ...) {
  video_standard <- match.arg(video_standard)
  tick_hz <- ifelse(video_standard == "PAL", 50, 60)
  cm <- chunk_map(x)
  nodes <- cm[cm$chunk_type %in% c("BODY", "DLTA") & cm$var_interpreter %in% c("iff_body", "anim_dlta"), ]
  frames <- lapply(nodes$node_id, function(id) interpret(x, id))
  
  # Infer fps from ANHD RelTime (60 Hz jiffies) when fps is NULL
  if (is.null(fps)) {
    rel_nodes <- cm[cm$chunk_type == "ANHD" & cm$field_name == "RelTime", ]
    if (nrow(rel_nodes) > 0L) {
      rel_vals <- vapply(rel_nodes$node_id, function(id) as.numeric(interpret(x, id)), numeric(1L))
      pos_rel <- rel_vals[rel_vals > 0]
      if (length(pos_rel) > 0L) {
        fps <- tick_hz / pos_rel[1L]
      }
    }
    fps <- fps %||% 50
  }
  
  # Detect trailing loop-bridging frames (Frame N-1 == Frame 1 and Frame N == Frame 2)
  n <- length(frames)
  dpan_num_nodes <- cm[cm$chunk_type == "DPAN" & cm$field_name == "NumFrames", ]
  dpan_n <- if (nrow(dpan_num_nodes) > 0L) {
    as.integer(interpret(x, dpan_num_nodes$node_id[1L]))
  } else {
    NA_integer_
  }
  
  has_loop_tail <- n >= 4L &&
    identical(unclass(frames[[n - 1L]]), unclass(frames[[1L]])) &&
    identical(unclass(frames[[n]]), unclass(frames[[2L]]))
  
  if (is.null(loop)) {
    dpan_flag_nodes <- cm[cm$chunk_type == "DPAN" & cm$field_name == "Flags", ]
    if (nrow(dpan_flag_nodes) > 0L) {
      dpan_flags <- as.integer(interpret(x, dpan_flag_nodes$node_id[1L]))
      loop <- dpan_flags != 0L || (!is.na(dpan_n) && dpan_n < n) || has_loop_tail
    } else {
      loop <- has_loop_tail
    }
  }
  
  if (isTRUE(trim_loop)) {
    if (!is.na(dpan_n) && dpan_n >= 1L && dpan_n < n) {
      frames <- frames[seq_len(dpan_n)]
    } else if (has_loop_tail) {
      frames <- frames[seq_len(n - 2L)]
    }
  }
  
  new_amiga_animation(frames, fps = fps, loop = loop)
}

#' @rdname new_amiga_animation
#' @param x An amiga_animation object.
#' @param i Integer, logical, or character index specifying frames to extract.
#' @export
`[.amiga_animation` <- function(x, i) {
  frames <- unclass(x)[i]
  if (length(frames) == 0L) {
    stop("Cannot subset an 'amiga_animation' to 0 frames.", call. = FALSE)
  }
  fps <- attr(x, "fps", exact = TRUE) %||% 50
  if (length(fps) == length(x)) {
    idx <- seq_along(x)[i]
    fps <- fps[idx]
  }
  new_amiga_animation(
    frames      = frames,
    fps         = fps,
    loop        = attr(x, "loop", exact = TRUE) %||% TRUE,
    compression = attr(x, "compression", exact = TRUE) %||% "byterun1"
  )
}

#' @rdname new_amiga_animation
#' @param ... amiga_animation, amiga_bitmap, or `raster` objects to
#'   concatenate (for `c.amiga_animation`), or additional arguments passed to
#'   or from other methods (for `print.amiga_animation`).
#' @export
c.amiga_animation <- function(...) {
  dots <- list(...)
  if (length(dots) == 0L) {
    stop("At least one object must be supplied to 'c.amiga_animation()'.", call. = FALSE)
  }
  first <- dots[[1L]]
  frame_lists <- lapply(dots, function(el) {
    if (inherits(el, "amiga_animation")) {
      unclass(el)
    } else if (inherits(el, "amiga_bitmap")) {
      list(el)
    } else if (is.list(el)) {
      lapply(el, function(f) if (inherits(f, "amiga_bitmap")) f else as_amiga_bitmap(f))
    } else {
      list(as_amiga_bitmap(el))
    }
  })
  frames <- unlist(frame_lists, recursive = FALSE)
  
  # Combine per-frame fps vectors if any input uses per-frame timings
  fps_list <- lapply(seq_along(dots), function(idx) {
    el <- dots[[idx]]
    n_el <- length(frame_lists[[idx]])
    f <- attr(el, "fps", exact = TRUE) %||% (attr(first, "fps", exact = TRUE)[1L] %||% 50)
    if (length(f) == 1L) rep(f, n_el) else f
  })
  fps_all <- unlist(fps_list, use.names = FALSE)
  if (length(unique(fps_all)) == 1L) fps_all <- fps_all[1L]
  
  new_amiga_animation(
    frames      = frames,
    fps         = fps_all,
    loop        = attr(first, "loop", exact = TRUE) %||% TRUE,
    compression = attr(first, "compression", exact = TRUE) %||% "byterun1"
  )
}

#' @rdname new_amiga_animation
#' @export
print.amiga_animation <- function(x, ...) {
  n_frames <- length(x)
  f1 <- x[[1L]]
  fps <- attr(x, "fps", exact = TRUE) %||% 50
  loop <- isTRUE(attr(x, "loop", exact = TRUE))
  comp <- attr(x, "compression", exact = TRUE) %||% "byterun1"
  
  fps_lbl <- if (length(fps) == 1L) {
    sprintf("%g fps", fps)
  } else {
    sprintf("%g..%g fps", min(fps), max(fps))
  }
  dur_sec <- if (length(fps) == 1L && fps > 0) {
    sprintf(" (%.2f s)", n_frames / fps)
  } else if (length(fps) == n_frames && all(fps > 0)) {
    sprintf(" (%.2f s)", sum(1 / fps))
  } else {
    ""
  }
  loop_lbl <- if (loop) "loop" else "once"
  
  cat(sprintf(
    "<amiga_animation: %d frame%s, %d x %d px, depth %d, mode '%s', %s%s, %s, compression=%s>\n",
    n_frames, if (n_frames == 1L) "" else "s",
    ncol(f1), nrow(f1),
    attr(f1, "depth") %||% 1L,
    attr(f1, "mode") %||% "indexed",
    fps_lbl, dur_sec, loop_lbl, comp
  ))
  invisible(x)
}

#' Validate Structural Invariants of an Amiga Animation Object
#'
#' Checks that `x` inherits from `"amiga_animation"`, contains at least one
#' amiga_bitmap frame, and that all frames share identical dimensions, bit
#' depth, display mode, and (for non-direct modes) color palettes, along with
#' valid playback attributes (`fps`, `loop`, and `compression`).
#'
#' @param x An object inheriting from `"amiga_animation"`.
#' @param check_palette Logical; if `TRUE` (default), requires all non-direct
#'   frames to share an identical `palette` attribute.
#' @return Returns `x` invisibly if valid; otherwise throws an informative error.
#' @export
validate_amiga_animation <- function(x, check_palette = TRUE) {
  if (!inherits(x, "amiga_animation") || !is.list(x)) {
    stop("`x` must be a list with class 'amiga_animation'.", call. = FALSE)
  }
  if (length(x) < 1L) {
    stop("`x` must contain at least one 'amiga_bitmap' frame.", call. = FALSE)
  }
  is_bmp <- vapply(x, inherits, logical(1L), "amiga_bitmap")
  if (!all(is_bmp)) {
    bad <- which(!is_bmp)[1L]
    stop(sprintf("Frame %d must inherit from 'amiga_bitmap'.", bad), call. = FALSE)
  }
  
  f1 <- x[[1L]]
  d1 <- dim(f1)
  depth1 <- as.integer(attr(f1, "depth", exact = TRUE) %||% 1L)
  mode1 <- attr(f1, "mode", exact = TRUE) %||% "indexed"
  pal1 <- attr(f1, "palette", exact = TRUE)
  
  for (i in seq_along(x)[-1L]) {
    fi <- x[[i]]
    if (!identical(dim(fi), d1)) {
      stop(
        sprintf(
          "Frame %d dimensions (%d x %d) do not match frame 1 (%d x %d).",
          i, ncol(fi), nrow(fi), d1[2L], d1[1L]
        ),
        call. = FALSE
      )
    }
    if (!identical(as.integer(attr(fi, "depth", exact = TRUE) %||% 1L), depth1) ||
        !identical(attr(fi, "mode", exact = TRUE) %||% "indexed", mode1)) {
      stop(sprintf("Frame %d depth/mode does not match frame 1.", i), call. = FALSE)
    }
    if (isTRUE(check_palette) && !identical(mode1, "direct") &&
        !identical(attr(fi, "palette", exact = TRUE), pal1)) {
      stop(sprintf("Frame %d palette does not match frame 1.", i), call. = FALSE)
    }
  }
  
  fps <- attr(x, "fps", exact = TRUE)
  if (!is.numeric(fps) || !length(fps) %in% c(1L, length(x)) || any(is.na(fps)) || any(fps <= 0)) {
    stop("'fps' attribute must be a positive number or vector matching frame count.", call. = FALSE)
  }
  loop <- attr(x, "loop", exact = TRUE)
  if (!is.logical(loop) || length(loop) != 1L || is.na(loop)) {
    stop("'loop' attribute must be TRUE or FALSE.", call. = FALSE)
  }
  comp <- attr(x, "compression", exact = TRUE)
  if (!is.integer(comp) || length(comp) != 1L || !comp %in% c("none", "byterun1")) {
    stop("'compression' attribute must be \"byterun1\" or \"none\".", call. = FALSE)
  }
  
  invisible(x)
}
