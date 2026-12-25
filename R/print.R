# R/print.R

#' Print a concise structural overview of an amiga_raw object
#'
#' @param x An `"amiga_raw"` object.
#' @param tree TODO
#' @param max_depth Maximum tree depth to display (default `2`).
#' @param ... Unused; included for S3 generic compatibility.
#' @return Returns `x` invisibly.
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

#' Print an interpreted amiga_val without cluttering attributes
#'
#' @param x An `"amiga_val"` object.
#' @param ... Passed to `print()`.
#' @return Returns `x` invisibly.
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

#' Print an interpreted amiga_struct_list without cluttering attributes
#'
#' @param x An `"amiga_struct_list"` object.
#' @param max_items TODO
#' @param ... Passed to `print()`.
#' @return Returns `x` invisibly.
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
