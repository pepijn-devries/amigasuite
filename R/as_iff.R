#' Convert an Amiga Media Object to an IFF Container
#'
#' Encodes an `amiga_sample`, `amiga_bitmap`, or `amiga_animation` object into a
#' validated `amiga_raw` IFF container (`FORM 8SVX`, `FORM 16SV`, `FORM ILBM`,
#' or `FORM ANIM`).
#'
#' @param x Object to convert.
#' @inheritParams as_amiga_animation
#' @param ... Additional arguments passed to S3 methods.
#' @returns An S3 object inheriting from `"amiga_iff"` and `"amiga_raw"`.
#' @examples
#' mat <- matrix(c("#000000", "#FFFFFF"), 2, 2)
#' bmp <- as_amiga_bitmap(mat, depth = 1L)
#' ilbm <- as_iff(bmp)
#' anim <- new_amiga_animation(list(bmp, bmp), fps = 25)
#' anim_iff <- as_iff(anim)
#' @include animation.R
#' @export
as_iff <- function(x, ...) {
  UseMethod("as_iff")
}

wrap_iff_chunk <- function(tag, payload) {
  pad <- if (length(payload) %% 2L == 1L) as.raw(0L) else raw(0L)
  c(
    cpp_encode_chunk(tag, "string_ascii", 4, NULL),
    cpp_encode_chunk(length(payload), "uint32", 4, NULL),
    payload,
    pad
  )
}

wrap_iff_form <- function(form_tag, chunks) {
  inner <- c(cpp_encode_chunk(form_tag, "string_ascii", 4, NULL), unlist(chunks, use.names = FALSE))
  wrap_iff_chunk("FORM", inner)
}

build_schema_chunk <- function(tag, fields = list()) {
  sub <- .format_lib[.format_lib$file_type == "iff" & .format_lib$chunk_type == tag, , drop = FALSE]
  parts <- lapply(seq_len(nrow(sub)), function(k) {
    fname <- sub$field_name[k]
    blen <- suppressWarnings(as.numeric(sub$byte_length[k]))
    val <- if (fname %in% names(fields)) {
      fields[[fname]]
    } else if (identical(sub$var_interpreter[k], "raw") && !is.na(blen)) {
      raw(as.integer(blen))
    } else {
      stop(sprintf("Missing required field '%s' for IFF chunk '%s'.", fname, tag), call. = FALSE)
    }
    cpp_encode_chunk(val, sub$var_interpreter[k], blen, NULL)
  })
  wrap_iff_chunk(tag, unlist(parts, use.names = FALSE))
}

#' @rdname as_iff
#' @export
as_iff.amiga_sample <- function(x, ...) {
  bits <- attr(x, "bit_depth", exact = TRUE) %||% 8L
  rate <- as.integer(round(attr(x, "sample_rate", exact = TRUE) %||% 8363))
  has_loop <- isTRUE(attr(x, "loop", exact = TRUE))
  l_start <- as.integer(attr(x, "loop_start", exact = TRUE) %||% 0L)
  l_len <- as.integer(attr(x, "loop_length", exact = TRUE) %||% 0L)
  vol <- as.integer(round((attr(x, "volume", exact = TRUE) %||% 1) * 65536))
  
  n_frames <- nrow(x)
  one_shot <- if (has_loop) l_start else n_frames
  rep_len <- if (has_loop) l_len else 0L
  
  vhdr <- build_schema_chunk("VHDR", list(
    OneShotHiSamples  = one_shot,
    RepeatHiSamples   = rep_len,
    SamplesPerHiCycle = 0L,
    SamplesPerSec     = rate,
    CtOctave          = 1L,
    SCompression      = 0L,
    Volume            = vol
  ))
  
  chunks <- list(vhdr)
  if (ncol(x) == 2L) {
    chunks[[length(chunks) + 1L]] <- build_schema_chunk("CHAN", list(ChannelMask = 6L))
  }
  
  pcm_type <- if (bits == 16L) "int16" else "int8"
  pcm_bytes <- cpp_encode_chunk(as.vector(x), pcm_type, NA_real_, NULL)
  chunks[[length(chunks) + 1L]] <- wrap_iff_chunk("BODY", pcm_bytes)
  
  form_tag <- if (bits == 16L) "16SV" else "8SVX"
  new_amiga_raw(wrap_iff_form(form_tag, chunks), file_type = "iff")
}

aspect_to_pair <- function(asp) {
  if (!is.numeric(asp) || length(asp) != 1L || is.na(asp) || asp <= 0) {
    return(c(10L, 10L))
  }
  if (isTRUE(all.equal(asp, 1.0, tolerance = 1e-3))) return(c(10L, 10L))
  if (isTRUE(all.equal(asp, 2.0, tolerance = 1e-3))) return(c(10L, 20L))
  if (isTRUE(all.equal(asp, 0.5, tolerance = 1e-3))) return(c(20L, 10L))
  if (asp >= 1.0) {
    c(10L, min(255L, max(1L, as.integer(round(10 * asp)))))
  } else {
    c(min(255L, max(1L, as.integer(round(10 / asp)))), 10L)
  }
}

build_ilbm_chunks <- function(x, compression = c("byterun1", "none"), brush = FALSE,
                              grab = c(0L, 0L), transparent_colour = 0L) {
  w <- ncol(x)
  h <- nrow(x)
  depth <- as.integer(attr(x, "depth", exact = TRUE) %||% 1L)
  mode <- attr(x, "mode", exact = TRUE) %||% "indexed"
  pal <- attr(x, "palette", exact = TRUE)
  asp <- aspect_to_pair(attr(x, "pixel_aspect", exact = TRUE) %||% 1.0)
  comp <- match.arg(compression)
  if (!comp %in% c("byterun1", "none")) {
    stop("`compression` for ILBM must be \"none\" or \"byterun1\".", call. = FALSE)
  }
  comp <- reverse_lookup(paste0("cmp", comp), "BMHD:Compression", mode = "singular")
  
  is_brush <- isTRUE(brush)
  masking <- ifelse(
    is_brush,
    reverse_lookup("mskHasTransparentColor", "BMHD:Masking", mode = "singular"),
    reverse_lookup("mskNone", "BMHD:Masking", mode = "singular"))
  trans_col <- if (is_brush) as.integer(transparent_colour) else 0L
  
  bmhd <- build_schema_chunk("BMHD", list(
    Width            = w,
    Height           = h,
    XOrigin          = 0L,
    YOrigin          = 0L,
    NumPlanes        = depth,
    Masking          = masking,
    Compression      = comp,
    TransparentColor = trans_col,
    XAspect          = asp[1L],
    YAspect          = asp[2L],
    PageWidth        = if (is_brush) 320L else w,
    PageHeight       = if (is_brush) 256L else h
  ))
  
  chunks <- list(bmhd)
  
  if (!identical(mode, "direct") && length(pal) > 0L) {
    cmap_pal <- if (identical(mode, "ehb") && length(pal) > 32L) pal[seq_len(32L)] else pal
    chunks[[length(chunks) + 1L]] <- build_schema_chunk("CMAP", list(Colors = cmap_pal))
  }
  
  if (is_brush) {
    grab_xy <- rep_len(as.integer(grab), 2L)
    chunks[[length(chunks) + 1L]] <- build_schema_chunk("GRAB", list(
      X = grab_xy[1L],
      Y = grab_xy[2L]
    ))
  } else {
    camg_names <- character(0)
    if (identical(mode, "ehb")) camg_names <- c(camg_names, "EXTRA_HALFBRITE")
    if (mode %in% c("ham6", "ham8")) camg_names <- c(camg_names, "HAM")
    if (w >= 640L) camg_names <- c(camg_names, "HIRES")
    if (h >= 400L) camg_names <- c(camg_names, "LACE")
    camg_val <- if (length(camg_names) > 0L) {
      reverse_lookup(camg_names, "CAMG:ViewportMode", mode = "multiple")
    } else {
      0
    }
    chunks[[length(chunks) + 1L]] <- build_schema_chunk("CAMG", list(ViewportMode = camg_val))
  }
  
  body_bytes <- cpp_encode_planar(x, depth, layout = "interleaved", plane_pick = 0L)
  if (comp == 1L) {
    row_bytes <- ((w + 15L) %/% 16L) * 2L
    body_bytes <- cpp_compress_byterun1(body_bytes, row_bytes)
  }
  chunks[[length(chunks) + 1L]] <- wrap_iff_chunk("BODY", body_bytes)
  chunks
}

#' @rdname as_iff
#' @param compression Character ILBM compression method (`"byterun1"` RLE,
#'   default; `"none"` = uncompressed).
#' @param brush Logical; if `TRUE`, formats the `ILBM` as a Deluxe Paint brush
#'   with `Masking = 2` (`TransparentColor`) and a `GRAB` hotspot chunk instead
#'   of a full-screen `CAMG` viewport.
#' @param grab Integer vector `c(x, y)` specifying the brush hotspot coordinate
#'   stored in the `GRAB` chunk when `brush = TRUE` (default `c(0L, 0L)`).
#' @param transparent_colour Integer colour index treated as transparent when
#'   `brush = TRUE` (default `0L`).
#' @export
as_iff.amiga_bitmap <- function(x, compression = c("byterun1", "none"), brush = FALSE,
                                grab = c(0L, 0L), transparent_colour = 0L, ...) {
  chunks <- build_ilbm_chunks(
    x,
    compression        = compression,
    brush              = brush,
    grab               = grab,
    transparent_colour = transparent_colour
  )
  new_amiga_raw(wrap_iff_form("ILBM", chunks), file_type = "iff")
}

build_anhd_chunk <- function(operation, w, h, rel_time = 1L, interleave = 0L) {
  build_schema_chunk("ANHD", list(
    Operation  = ifelse(operation == "op5", 5L, 0L),
    Mask       = 0L,
    W          = as.integer(w),
    H          = as.integer(h),
    X          = 0L,
    Y          = 0L,
    AbsTime    = 0L,
    RelTime    = as.integer(rel_time),
    Interleave = as.integer(interleave),
    Bits       = 0L
  ))
}

#' @rdname as_iff
#' @param body_compression Character ILBM compression method used for Frame 1's
#'   initial `BODY` (and all frames when animation `compression == "none"`):
#'   `"byterun1"` (ByteRun1 PackBits RLE, default) or `"none"`
#'   (uncompressed).
#' @export
as_iff.amiga_animation <- function(
    x,
    body_compression = c("byterun1", "none"),
    video_standard = c("PAL", "NTSC"),...) {
  validate_amiga_animation(x)
  video_standard <- match.arg(video_standard)
  tick_hz <- ifelse(video_standard == "PAL", 50, 60)
  
  frames <- unclass(x)
  n_logical <- length(frames)
  fps <- attr(x, "fps", exact = TRUE) %||% 50
  loop <- isTRUE(attr(x, "loop", exact = TRUE))
  comp <- attr(x, "compression", exact = TRUE) %||% "op5"
  
  f1 <- frames[[1L]]
  w <- ncol(f1)
  h <- nrow(f1)
  
  # Convert fps (single rate or per-frame vector) to jiffies
  jiffies <- pmax(1L, as.integer(round(tick_hz / fps)))
  if (length(jiffies) == 1L) {
    jiffies <- rep(jiffies, n_logical)
  }
  
  # Append the 2 double-buffered loop-bridging frames when looping in Mode 5
  emit_frames <- frames
  emit_jiffies <- jiffies
  if (loop && comp == "op5" && n_logical >= 2L) {
    emit_frames <- c(emit_frames, list(frames[[1L]], frames[[2L]]))
    emit_jiffies <- c(emit_jiffies, jiffies[1L], jiffies[2L])
  } else if (loop && comp == "op5" && n_logical == 1L) {
    emit_frames <- c(emit_frames, list(frames[[1L]], frames[[1L]]))
    emit_jiffies <- c(emit_jiffies, jiffies[1L], jiffies[1L])
  }
  
  sub_forms <- vector("list", length(emit_frames))

  # Frame 1: full ILBM header (BMHD, CMAP, CAMG) + ANHD (Op 0) + BODY
  f1_chunks <- build_ilbm_chunks(f1, compression = body_compression, brush = FALSE)
  anhd_1 <- build_anhd_chunk(operation = 0L, w = w, h = h, rel_time = emit_jiffies[1L], interleave = 0L)
  f1_extra <- list(anhd_1)
  if (loop && comp == "op5") {
    f1_extra[[length(f1_extra) + 1L]] <- build_schema_chunk("DPAN", list(
      Version   = 4L,
      NumFrames = as.integer(n_logical),
      Flags     = 0L
    ))
  }
  sub_forms[[1L]] <- wrap_iff_form("ILBM", c(
    f1_chunks[-length(f1_chunks)],
    f1_extra,
    list(f1_chunks[[length(f1_chunks)]])
  ))
  
  # Frames 2..M: ANHD + either BODY (Op 0) or double-buffered Mode 5 DLTA (Op 5)
  for (i in seq_along(emit_frames)[-1L]) {
    anhd_i <- build_anhd_chunk(operation = comp, w = w, h = h, rel_time = emit_jiffies[i], interleave = 0L)
    if (comp == "none") {
      fi_chunks <- build_ilbm_chunks(emit_frames[[i]], compression = body_compression, brush = FALSE)
      sub_forms[[i]] <- wrap_iff_form("ILBM", list(anhd_i, fi_chunks[[length(fi_chunks)]]))
    } else {
      # Double-buffered interleave = 0: delta is computed relative to frame i - 2 (or frame 1 for i == 2)
      ref_idx <- if (i == 2L) 1L else (i - 2L)
      dlta_bytes <- cpp_encode_chunk(
        list(curr = emit_frames[[i]], prev = emit_frames[[ref_idx]]),
        "anim_dlta",
        NA_real_,
        NULL
      )
      sub_forms[[i]] <- wrap_iff_form("ILBM", list(anhd_i, wrap_iff_chunk("DLTA", dlta_bytes)))
    }
  }

  new_amiga_raw(wrap_iff_form("ANIM", sub_forms), file_type = "iff")
}

#' @rdname as_iff
#' @param chunk_type Character string specifying the 4-character IFF text chunk
#'   identifier when `x` is a character vector: one of `"CHRS"` (default,
#'   character stream inside `FORM FTXT`), `"NAME"` (work/document title),
#'   `"AUTH"` (author name), `"(c) "` (copyright notice), or `"ANNO"`
#'   (annotation/comment). Multiple elements in `x` are written as sequential
#'   chunks of `chunk_type` (or joined with newlines when `collapse = TRUE`).
#' @param form_type Character string specifying a valid 4-character IFF `FORM`
#'   subtype registered in `.lookup_lib` (`FormType`, such as `"FTXT"`,
#'   `"ILBM"`, `"8SVX"`, `"16SV"`, `"ANIM"`, `"SMUS"`, or `"PREF"`). Defaults
#'   to `"FTXT"` (Amiga IFF Formatted Text).
#' @param collapse Logical; if `TRUE` and `length(x) > 1L`, collapses `x` into
#'   a single chunk separated by `"\n"` rather than emitting one chunk per
#'   element. Defaults to `FALSE`.
#' @export
as_iff.character <- function(x,
                             chunk_type = c("CHRS", "NAME", "AUTH", "(c) ", "ANNO"),
                             form_type = "FTXT",
                             collapse = FALSE,
                             ...) {
  chunk_type <- match.arg(chunk_type)
  
  iff_fmt <- .format_lib[.format_lib$file_type == "iff", , drop = FALSE]
  dep_forms <- unlist(
    regmatches(iff_fmt$interpret_dependencies, gregexpr("(?<=FormType:)[^|,]+", iff_fmt$interpret_dependencies, perl = TRUE)),
    use.names = FALSE
  )
  guess_row <- .guess_lib[.guess_lib$file_type == "iff" & .guess_lib$check_type == "bytes_in" & .guess_lib$offset == 8L, , drop = FALSE]
  guess_forms <- if (nrow(guess_row) > 0L) trimws(unlist(strsplit(as.character(guess_row$pattern[1L]), ",", fixed = TRUE))) else character(0)
  
  valid_forms <- unique(c("FTXT", dep_forms, guess_forms))
  if (!is.character(form_type) || length(form_type) != 1L || !(form_type %in% valid_forms)) {
    stop(
      sprintf(
        "`form_type` must be one of the valid IFF FormTypes: %s.",
        paste(sprintf("\"%s\"", valid_forms), collapse = ", ")
      ),
      call. = FALSE
    )
  }
  
  if (length(x) == 0L) {
    x <- ""
  }
  if (anyNA(x)) {
    stop("`x` cannot contain NA values.", call. = FALSE)
  }
  if (isTRUE(collapse) && length(x) > 1L) {
    x <- paste(x, collapse = "\n")
  }
  
  chunks <- lapply(x, function(txt) {
    payload <- cpp_encode_chunk(txt, "string_ascii", NA_real_, NULL)
    wrap_iff_chunk(chunk_type, payload)
  })
  
  new_amiga_raw(wrap_iff_form(form_type, chunks), file_type = "iff")
}
