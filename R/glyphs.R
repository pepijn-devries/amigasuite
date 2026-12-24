#' Extract or construct an Amiga diskfont glyph collection
#'
#' Slices the glyph strike bitmap (\code{CharData}) of a \code{diskfont}
#' \code{amiga_raw} object into an \code{amiga_glyphs} collection indexed by
#' integer position or single character.
#'
#' @param x An \code{amiga_raw} object with \code{file_type == "diskfont"}, or a
#'   named \code{list} of 1-bit \code{amiga_bitmap} matrices.
#' @param lo_char Optional integer ASCII code of the first glyph (inferred
#'   from \code{x$tf_LoChar} when \code{x} is an \code{amiga_raw}).
#' @param hi_char Optional integer ASCII code of the last glyph (inferred
#'   from \code{x$tf_HiChar} when \code{x} is an \code{amiga_raw}).
#'
#' @return An object of class \code{amiga_glyphs}.
#' @export
amiga_glyphs <- function(x, lo_char = NULL, hi_char = NULL) {
  if (inherits(x, "amiga_raw")) {
    if (!identical(attr(x, "file_type"), "diskfont")) {
      stop("`x` must have file_type 'diskfont'.", call. = FALSE)
    }
    lo <- as.integer(x$tf_LoChar)
    hi <- as.integer(x$tf_HiChar)
    codes <- seq.int(lo, hi)
    glyph_names <- c(vapply(codes, intToUtf8, character(1L)), ".notdef")
    
    loc <- matrix(as.integer(x$CharLoc), nrow = 2L)
    if (ncol(loc) != length(glyph_names)) {
      stop("`CharLoc` entry count does not match tf_LoChar..tf_HiChar + 1.", call. = FALSE)
    }
    bitmaps <- slice_amiga_bitmap(
      x$CharData,
      x_offset = loc[1L, ],
      width = loc[2L, ],
      names = glyph_names
    )
    cmap <- chunk_map(x)
    space <- if ("CharSpace" %in% cmap$field_name) as.integer(x$CharSpace) else NULL
    kern <- if ("CharKern" %in% cmap$field_name) as.integer(x$CharKern) else NULL
    
    return(structure(
      bitmaps,
      class = "amiga_glyphs",
      lo_char = lo,
      hi_char = hi,
      height = as.integer(x$tf_YSize),
      space = space,
      kern = kern
    ))
  }
  
  if (!is.list(x) || length(x) == 0L || !all(vapply(x, inherits, logical(1L), "amiga_bitmap"))) {
    stop("`x` must be a 'diskfont' amiga_raw object or a non-empty list of 'amiga_bitmap' objects.", call. = FALSE)
  }
  heights <- vapply(x, nrow, integer(1L))
  if (length(unique(heights)) != 1L) {
    stop("All glyphs in an 'amiga_glyphs' collection must have identical height.", call. = FALSE)
  }
  lo <- if (is.null(lo_char)) 32L else as.integer(lo_char)
  hi <- if (is.null(hi_char)) lo + length(x) - 2L else as.integer(hi_char)
  if (is.null(names(x))) {
    names(x) <- c(vapply(seq.int(lo, hi), intToUtf8, character(1L)), ".notdef")[seq_along(x)]
  }
  structure(
    x,
    class = "amiga_glyphs",
    lo_char = lo,
    hi_char = hi,
    height = heights[1L]
  )
}

#' Write an amiga_glyphs collection back into a diskfont object
#'
#' Packs the glyph bitmaps horizontally into a 16-bit word-aligned strike
#' bitmap and updates \code{CharLoc} and \code{CharData} (as well as
#' \code{CharSpace} and \code{CharKern} if present) on \code{x}.
#'
#' @param x An \code{amiga_raw} object with \code{file_type == "diskfont"}.
#' @param value An \code{amiga_glyphs} object.
#'
#' @return The updated \code{amiga_raw} object.
#' @export
`amiga_glyphs<-` <- function(x, value) {
  if (!inherits(x, "amiga_raw") || !identical(attr(x, "file_type"), "diskfont")) {
    stop("`x` must be a 'diskfont' amiga_raw object.", call. = FALSE)
  }
  if (!inherits(value, "amiga_glyphs")) {
    stop("`value` must be an 'amiga_glyphs' object.", call. = FALSE)
  }
  expected_n <- as.integer(x$tf_HiChar) - as.integer(x$tf_LoChar) + 2L
  if (length(value) != expected_n) {
    stop(sprintf("Expected %d glyphs, got %d.", expected_n, length(value)), call. = FALSE)
  }
  h <- as.integer(x$tf_YSize)
  if (any(vapply(value, nrow, integer(1L)) != h)) {
    stop(sprintf("All glyphs must have height %d.", h), call. = FALSE)
  }
  
  # Deduplicate identical glyph bitmaps so shared slices are not duplicated
  widths <- vapply(value, ncol, integer(1L))
  keys <- vapply(value, function(m) {
    paste0(ncol(m), ":", paste(as.integer(m), collapse = ""))
  }, character(1L))
  uniq_idx <- which(!duplicated(keys))
  uniq_widths <- widths[uniq_idx]
  uniq_offsets <- c(0L, cumsum(uniq_widths)[-length(uniq_widths)])
  offsets <- uniq_offsets[match(keys, keys[uniq_idx])]
  
  total_bits <- sum(uniq_widths)
  padded_cols <- as.integer(ceiling(max(1L, total_bits) / 16L) * 16L)
  new_modulo <- as.integer(padded_cols / 8L)
  old_modulo <- as.integer(x$tf_Modulo)
  
  strike <- matrix(0L, nrow = h, ncol = padded_cols)
  for (k in seq_along(uniq_idx)) {
    idx <- uniq_idx[k]
    if (uniq_widths[k] > 0L) {
      strike[, seq.int(uniq_offsets[k] + 1L, uniq_offsets[k] + uniq_widths[k])] <- as.matrix(value[[idx]])
    }
  }
  template <- x$CharData
  attrs <- attributes(template)
  attrs$dim <- dim(strike)
  attrs$dimnames <- NULL
  attributes(strike) <- attrs
  
  if (new_modulo != old_modulo) {
    delta_bytes <- as.integer((new_modulo - old_modulo) * h)
    if (delta_bytes %% 4L != 0L) {
      # Pad strike to a multiple of 4 bytes so CodeLongwords stays exact
      extra_cols <- as.integer(((4L - (delta_bytes %% 4L)) %% 4L) * 8L / h)
      if (extra_cols > 0L) {
        strike <- cbind(strike, matrix(0L, nrow = h, ncol = extra_cols))
        attributes(strike) <- c(list(dim = dim(strike)), attrs[setdiff(names(attrs), "dim")])
        new_modulo <- as.integer(ncol(strike) / 8L)
        delta_bytes <- as.integer((new_modulo - old_modulo) * h)
      }
    }
    cd_off <- as.integer(x$tf_CharData)
    cl_off <- as.integer(x$tf_CharLoc)
    cs_off <- as.integer(x$tf_CharSpace)
    ck_off <- as.integer(x$tf_CharKern)
    x$tf_Modulo <- new_modulo
    if (cl_off > cd_off) x$tf_CharLoc <- cl_off + delta_bytes
    if (cs_off > cd_off) x$tf_CharSpace <- cs_off + delta_bytes
    if (ck_off > cd_off) x$tf_CharKern <- ck_off + delta_bytes
    x$CodeLongwords <- as.integer(x$CodeLongwords) + as.integer(delta_bytes / 4L)
    x$HunkSizeSpec <- as.integer(x$HunkSizeSpec) + as.integer(delta_bytes / 4L)
  }
  
  x$CharLoc <- as.integer(rbind(offsets, widths))
  x$CharData <- strike
  
  cmap <- chunk_map(x)
  if (!is.null(attr(value, "space")) && "CharSpace" %in% cmap$field_name) {
    x$CharSpace <- as.integer(attr(value, "space"))
  }
  if (!is.null(attr(value, "kern")) && "CharKern" %in% cmap$field_name) {
    x$CharKern <- as.integer(attr(value, "kern"))
  }
  x
}

#' @export
`[.amiga_glyphs` <- function(x, i) {
  attrs <- attributes(x)
  sub <- unclass(x)[i]
  attrs$names <- names(sub)
  if (!is.null(attrs$space)) attrs$space <- attrs$space[match(names(sub), names(x))]
  if (!is.null(attrs$kern)) attrs$kern <- attrs$kern[match(names(sub), names(x))]
  attributes(sub) <- attrs
  sub
}

#' @export
`[[.amiga_glyphs` <- function(x, i) {
  unclass(x)[[i]]
}

#' @export
`$.amiga_glyphs` <- function(x, name) {
  unclass(x)[[name]]
}

validate_glyph_replacement <- function(x, val) {
  if (!inherits(val, "amiga_bitmap")) {
    stop("Replacement glyph must be an 'amiga_bitmap' object.", call. = FALSE)
  }
  if (!identical(as.integer(attr(val, "depth")), 1L)) {
    stop("Replacement glyph must have bit depth 1.", call. = FALSE)
  }
  h <- attr(x, "height")
  if (!is.null(h) && nrow(val) != h) {
    stop(sprintf("Replacement glyph height (%d) must match collection height (%d).", nrow(val), h), call. = FALSE)
  }
  val
}

#' @export
`[[<-.amiga_glyphs` <- function(x, i, value) {
  value <- validate_glyph_replacement(x, value)
  attrs <- attributes(x)
  lst <- unclass(x)
  lst[[i]] <- value
  attrs$names <- names(lst)
  attributes(lst) <- attrs
  lst
}

#' @export
`$<-.amiga_glyphs` <- function(x, name, value) {
  x[[name]] <- value
  x
}

#' @export
`[<-.amiga_glyphs` <- function(x, i, value) {
  if (inherits(value, "amiga_bitmap")) {
    value <- list(value)
  }
  if (!is.list(value)) {
    stop("Replacement must be an 'amiga_bitmap' or list of 'amiga_bitmap' objects.", call. = FALSE)
  }
  value <- lapply(value, validate_glyph_replacement, x = x)
  attrs <- attributes(x)
  lst <- unclass(x)
  lst[i] <- value
  attrs$names <- names(lst)
  attributes(lst) <- attrs
  lst
}

#' @export
print.amiga_glyphs <- function(x, ...) {
  lo <- attr(x, "lo_char")
  hi <- attr(x, "hi_char")
  h <- attr(x, "height")
  cat(sprintf("<amiga_glyphs: %d glyphs (ASCII %d..%d, height %d px)>\n", length(x), lo, hi, h))
  preview <- head(names(x), 12L)
  cat("  Names:", paste(shQuote(preview), collapse = ", "), if (length(x) > 12L) ", ..." else "", "\n", sep = "")
  invisible(x)
}
