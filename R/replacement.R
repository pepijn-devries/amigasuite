#' @export
`$<-.amiga_raw` <- function(x, name, value) {
  cmap <- attr(x, "chunk_map")
  file_type <- attr(x, "file_type")
  root_id <- cmap$node_id[is.na(cmap$parent_id)][1L]
  
  target <- cmap[
    !is.na(cmap$parent_id) &
      cmap$parent_id == root_id &
      cmap$field_name == name,
    , drop = FALSE
  ]
  if (nrow(target) == 0L) {
    stop(sprintf("Field '%s' not found in '%s'.", name, file_type), call. = FALSE)
  }
  
  update_amiga_node(x, target, value)
}

#' @export
`[[<-.amiga_raw` <- function(x, i, value) {
  if (is.character(i) && length(i) == 1L) {
    return(`$<-.amiga_raw`(x, i, value))
  }
  stop("Numeric indexing is only supported on struct_list fields.", call. = FALSE)
}

update_amiga_node <- function(x, target_rows, value) {
  cmap <- attr(x, "chunk_map")
  file_type <- attr(x, "file_type")
  raw_bytes <- as.raw(x)
  
  # 1. Handle struct_list data.frame replacement (e.g., temp$Lines <- df)
  if (nrow(target_rows) == 1L && identical(target_rows$struct_type[1L], "struct_list")) {
    return(update_struct_list(x, target_rows[1L, ], value))
  }
  
  # 2. Look up format rule and enforce mutability
  first <- target_rows[1L, ]
  rule <- .format_lib[
    .format_lib$file_type == file_type &
      .format_lib$chunk_type == first$chunk_type &
      .format_lib$field_name == first$field_name,
    , drop = FALSE
  ]
  if (nrow(rule) == 1L && "mutability" %in% names(rule)) {
    mut <- rule$mutability[1L]
    if (identical(mut, "immutable")) {
      stop(sprintf("Field '%s' is immutable and cannot be modified.", first$field_name), call. = FALSE)
    }
    if (identical(mut, "derived")) {
      stop(sprintf("Field '%s' is derived and updates automatically.", first$field_name), call. = FALSE)
    }
  }
  
  # 3. Build encode context (reusing build_decode_context for stage=pre fields)
  deps <- if (nrow(rule) == 1L && nzchar(rule$interpret_dependencies[1L])) {
    parse_dependencies(rule$interpret_dependencies[1L])
  } else {
    character(0)
  }
  stage <- if ("stage" %in% names(deps)) deps[["stage"]] else "post"
  ctx <- if (identical(stage, "pre")) {
    build_decode_context(x, cmap, first, rule, deps)
  } else {
    NULL
  }
  
  # Reverse-lookup in R for stage=post fields before encoding
  if (identical(stage, "post") && "table" %in% names(deps)) {
    mode <- if ("mode" %in% names(deps)) deps[["mode"]] else "singular"
    value <- reverse_lookup(value, table_name = deps[["table"]], mode = mode)
  }
  
  # 4. Encode via cpp_encode_chunk
  is_var <- nrow(rule) == 1L && startsWith(rule$byte_length[1L], "expr:")
  fixed_len <- if (is_var) NA_real_ else as.numeric(first$byte_length)
  
  encoded <- cpp_encode_chunk(
    val         = value,
    amiga_type  = first$var_interpreter,
    byte_length = fixed_len,
    context     = ctx
  )
  
  # 5. Unpack side-effects (e.g., list(value = list(raw...), SymbolTable = raw))
  side_effects <- list()
  if (is.list(encoded) && !is.raw(encoded)) {
    side_effects <- encoded[setdiff(names(encoded), "value")]
    byte_chunks <- encoded[["value"]]
  } else {
    byte_chunks <- list(encoded)
  }
  
  if (length(byte_chunks) != nrow(target_rows)) {
    stop(sprintf(
      "Expected %d encoded element(s) for '%s', got %d.",
      nrow(target_rows), first$field_name, length(byte_chunks)
    ), call. = FALSE)
  }
  
  # 6. Collect all byte patches (primary targets + side effects), sorted descending by offset
  patches <- lapply(seq_len(nrow(target_rows)), function(k) {
    list(
      node_id   = target_rows$node_id[k],
      parent_id = target_rows$parent_id[k],
      offset    = target_rows$offset[k],
      old_len   = target_rows$byte_length[k],
      new_bytes = byte_chunks[[k]]
    )
  })
  
  for (sname in names(side_effects)) {
    s_row <- cmap[cmap$field_name == sname, , drop = FALSE]
    if (nrow(s_row) == 1L) {
      patches[[length(patches) + 1L]] <- list(
        node_id   = s_row$node_id[1L],
        parent_id = s_row$parent_id[1L],
        offset    = s_row$offset[1L],
        old_len   = s_row$byte_length[1L],
        new_bytes = side_effects[[sname]]
      )
    }
  }
  
  # Apply patches from highest offset to lowest so earlier offsets stay valid
  ord <- order(vapply(patches, `[[`, numeric(1L), "offset"), decreasing = TRUE)
  for (p in patches[ord]) {
    raw_bytes <- splice_bytes(raw_bytes, p$offset, p$old_len, p$new_bytes)
    delta <- length(p$new_bytes) - p$old_len
    if (delta != 0L) {
      raw_bytes <- propagate_ancestor_sizes(raw_bytes, cmap, p$parent_id, delta)
    }
  }
  
  # 7. Re-map the updated raw buffer so all offsets, pad_bytes, and lengths are exact
  map_raw_data(raw_bytes, file_type, attr(x, "source_path"))
}
