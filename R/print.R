#' Print Amiga Objects
#'
#' Displays concise, human-readable summaries of `amiga_raw`, `amiga_val`,
#' `amiga_struct_list`, `amiga_animation`, `amiga_bitmap`, `amiga_sample`, and
#' `amiga_glyphs` objects without cluttering attributes.
#'
#' @param x An `amiga_raw`, `amiga_val`, `amiga_struct_list`,
#'   `amiga_animation`, `amiga_bitmap`, `amiga_sample`, or `amiga_glyphs`
#'   object.
#' @param tree Logical; if `TRUE`, prints an indented structural hierarchy of
#'   mapped chunks and fields up to `max_depth` (default `FALSE`).
#' @param max_depth Integer maximum tree depth to display when `tree = TRUE`
#'   (default `2L`).
#' @param max_items Integer maximum number of list entries to display before
#'   truncating with a summary count (default `10L`).
#' @param ... Additional arguments passed to underlying [base::print()]
#'   methods.
#' @returns Returns `x` invisibly.
#' @examples
#' mod <- read_amiga_raw(system.file("example-files", "mod.intro", package = "amigasuite"))
#' print(mod, tree = TRUE, max_depth = 1L)
#' print(mod$ModuleName)
#' print(mod$Samples, max_items = 2L)
#'
#' smp <- new_amiga_sample(c(0L, 64L, 127L, 0L, -128L, -64L))
#' print(smp)
#' @rdname print-amiga
#' @export
print.amiga_raw <- function(x, tree = FALSE, max_depth = 2L, ...) {
  cmap <- attr(x, "chunk_map", exact = TRUE)
  cls_label <- paste(class(x), collapse = " / ")
  n_nodes <- if (is.data.frame(cmap)) nrow(cmap) else 0L
  
  cat(sprintf("<%s> %s bytes | %d mapped nodes\n",
              cls_label, format(length(x), big.mark = ","), n_nodes))
  
  src_str <- source_path_string(attr(x, "source_path", exact = TRUE))
  if (!is.na(src_str) && nzchar(src_str)) {
    cat(sprintf("Source: %s\n", basename(src_str)))
  }
  
  if (tree && is.data.frame(cmap) && nrow(cmap) > 1L) {
    cat("\nStructure:\n")
    print_chunk_tree(cmap, parent_id = 1L, depth = 1L, max_depth = max_depth)
  }
  
  invisible(x)
}

# Recursive helper that groups repeated struct_list siblings for compact display
print_chunk_tree <- function(cmap, parent_id, depth, max_depth) {
  if (depth > max_depth) return(invisible(NULL))
  
  children <- cmap[!is.na(cmap$parent_id) & cmap$parent_id == parent_id, , drop = FALSE]
  if (nrow(children) == 0L) return(invisible(NULL))
  
  indent <- strrep("  ", depth)
  
  # Group consecutive runs of identical field_name (e.g. SampleInfo[1..31])
  rle_fields <- rle(children$field_name)
  row_idx <- 1L
  
  for (g in seq_along(rle_fields$lengths)) {
    run_len <- rle_fields$lengths[g]
    sub_rows <- children[row_idx:(row_idx + run_len - 1L), , drop = FALSE]
    row_idx <- row_idx + run_len
    
    first <- sub_rows[1L, ]
    total_bytes <- sum(sub_rows$byte_length + sub_rows$pad_bytes)
    
    if (run_len > 1L) {
      cat(sprintf(
        "%s- %s[1..%d] <%s> (offset: %d, total: %d B)\n",
        indent, first$field_name, run_len, first$chunk_type, first$offset, total_bytes
      ))
      # Show fields of the first element as a template if within max_depth
      if (depth < max_depth) {
        print_chunk_tree(cmap, parent_id = first$node_id, depth = depth + 1L, max_depth = max_depth)
      }
    } else {
      type_tag <- if (first$var_interpreter == "struct") first$chunk_type else first$var_interpreter
      cat(sprintf(
        "%s- %s <%s> (offset: %d, size: %d B)\n",
        indent, first$field_name, type_tag, first$offset, first$byte_length
      ))
      if (first$var_interpreter == "struct" && depth < max_depth) {
        print_chunk_tree(cmap, parent_id = first$node_id, depth = depth + 1L, max_depth = max_depth)
      }
    }
  }
}

#' @rdname print-amiga
#' @export
print.amiga_val <- function(x, ...) {
  amiga_type <- attr(x, "amiga_type", exact = TRUE)
  clean <- x
  attr_keep <- attributes(clean)[c("names", "levels")]
  if (inherits(clean, "factor")) attr_keep$class <- "factor"
  attributes(clean) <- attr_keep
  if (!is.null(amiga_type)) {
    cat(sprintf("<amiga_val:%s>\n", amiga_type))
  }
  print(clean, ...)
  invisible(x)
}

#' @rdname print-amiga
#' @export
print.amiga_struct_list <- function(x, max_items = 10L, ...) {
  n <- length(x)
  label <- attr(x, "field_name", exact = TRUE) %||% "struct_list"
  ctype <- attr(x, "chunk_type", exact = TRUE)
  header <- if (!is.null(ctype) && nzchar(ctype)) {
    sprintf("<amiga_struct_list (%s): %d %s>", ctype, n, if (n == 1L) "entry" else "entries")
  } else {
    sprintf("<amiga_struct_list (%s): %d %s>", label, n, if (n == 1L) "entry" else "entries")
  }
  cat(header, "\n", sep = "")
  
  show_n <- min(n, as.integer(max_items))
  for (i in seq_len(show_n)) {
    el <- x[[i]]
    if (is.list(el) && !is.null(el$ChunkID)) {
      sz <- if (!is.null(el$ChunkSize)) sprintf(" (%s B)", el$ChunkSize) else ""
      cat(sprintf("  [%d] %s%s\n", i, el$ChunkID, sz))
    } else if (is.list(el) && length(names(el)) > 0L) {
      cat(sprintf("  [%d] <struct: %s>\n", i, paste(names(el), collapse = ", ")))
    } else {
      cat(sprintf("  [%d] <%s>\n", i, paste(class(el), collapse = "/")))
    }
  }
  if (n > show_n) {
    cat(sprintf("  ... and %d more %s\n", n - show_n, if (n - show_n == 1L) "entry" else "entries"))
  }
  invisible(x)
}

#' @rdname print-amiga
#' @export
print.amiga_animation <- function(x, ...) {
  n_frames <- length(x)
  f1 <- x[[1L]]
  fps <- attr(x, "fps", exact = TRUE) %||% 50
  loop <- isTRUE(attr(x, "loop", exact = TRUE))
  comp <- attr(x, "compression", exact = TRUE) %||% "op5"
  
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

#' @rdname print-amiga
#' @export
print.amiga_bitmap <- function(x, ...) {
  cat(sprintf(
    "<amiga_bitmap: %d x %d px, depth %d, mode '%s', aspect %.2f>\n",
    ncol(x), nrow(x), attr(x, "depth"), attr(x, "mode"),
    attr(x, "pixel_aspect") %||% 1.0
  ))
  invisible(x)
}

#' @rdname print-amiga
#' @export
print.amiga_sample <- function(x, ...) {
  n_samples <- nrow(x)
  n_ch      <- ncol(x)
  rate      <- attr(x, "sample_rate") %||% NA_real_
  bits      <- attr(x, "bit_depth") %||% 8L
  has_loop  <- isTRUE(attr(x, "loop"))
  l_start   <- attr(x, "loop_start") %||% 0L
  l_len     <- attr(x, "loop_length") %||% 0L
  comp      <- attr(x, "compression") %||% "none"
  
  ch_lbl   <- if (n_ch == 2L) "stereo" else "mono"
  dur_sec  <- if (!is.na(rate) && rate > 0) sprintf(" (%.3f s)", n_samples / rate) else ""
  loop_lbl <- if (has_loop) sprintf("loop [%d..%d]", l_start, l_start + l_len) else "one-shot"
  
  cat(sprintf(
    "<amiga_sample: %d frames, %d-bit %s @ %g Hz%s, %s, compression=%s>\n",
    n_samples, bits, ch_lbl, rate, dur_sec, loop_lbl, comp
  ))
  
  if (n_samples > 0L) {
    preview_n <- min(n_samples, 6L)
    vals <- x[seq_len(preview_n), , drop = FALSE]
    if (n_ch == 1L) {
      cat("  [1:", preview_n, "] ", paste(vals[, 1L], collapse = " "),
          if (n_samples > preview_n) " ..." else "", "\n", sep = "")
    } else {
      cat("  L [1:", preview_n, "] ", paste(vals[, 1L], collapse = " "),
          if (n_samples > preview_n) " ..." else "", "\n", sep = "")
      cat("  R [1:", preview_n, "] ", paste(vals[, 2L], collapse = " "),
          if (n_samples > preview_n) " ..." else "", "\n", sep = "")
    }
  }
  invisible(x)
}

#' @rdname print-amiga
#' @export
print.amiga_glyphs <- function(x, ...) {
  lo <- attr(x, "lo_char")
  hi <- attr(x, "hi_char")
  h <- attr(x, "height")
  cat(sprintf("<amiga_glyphs: %d glyphs (ASCII %d..%d, height %d px)>\n", length(x), lo, hi, h))
  preview <- utils::head(names(x), 12L)
  cat("  Names:", paste(shQuote(preview), collapse = ", "), if (length(x) > 12L) ", ..." else "", "\n", sep = "")
  invisible(x)
}
