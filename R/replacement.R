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
  
  # 1. Handle struct_list and struct container replacements
  sl_idx <- which(target_rows$var_interpreter == "struct_list")
  if (length(sl_idx) == 1L) {
    return(update_struct_list(x, target_rows[sl_idx, , drop = FALSE], value))
  }
  if (all(target_rows$var_interpreter == "struct") && nrow(target_rows) > 1L) {
    return(update_struct_list(x, target_rows, value))
  }
  if (nrow(target_rows) == 1L && identical(target_rows$var_interpreter[1L], "struct")) {
    return(update_struct(x, target_rows[1L, , drop = FALSE], value))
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
  if (!is.null(ctx)) {
    ctx$target_node_ids <- as.integer(target_rows$node_id)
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
    if ("value_node_ids" %in% names(encoded)) {
      v_ids <- encoded[["value_node_ids"]]
      target_rows <- cmap[match(v_ids, cmap$node_id), , drop = FALSE]
    }
    side_effects <- encoded[setdiff(names(encoded), c("value", "value_node_ids"))]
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
  for (k in seq_len(nrow(target_rows))) {
    se <- apply_size_side_effect(rule, target_rows[k, , drop = FALSE], length(byte_chunks[[k]]), cmap)
    if (!is.null(se)) {
      patches[[length(patches) + 1L]] <- list(
        node_id = se$row$node_id, parent_id = se$row$parent_id,
        offset = se$row$offset, old_len = se$row$byte_length, new_bytes = se$bytes
      )
    }
  }
  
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

update_struct <- function(x, parent_row, value) {
  if (!is.list(value) || is.null(names(value))) {
    stop("Expected a named list when updating a struct field.", call. = FALSE)
  }
  cmap <- attr(x, "chunk_map")
  file_type <- attr(x, "file_type")
  kids <- cmap[!is.na(cmap$parent_id) & cmap$parent_id == parent_row$node_id, , drop = FALSE]
  if (nrow(kids) == 1L && kids$field_name[1L] %in% names(value)) {
    return(update_amiga_node(x, kids[1L, , drop = FALSE], value[[kids$field_name[1L]]]))
  }
  cur <- interpret_node(x, cmap, file_type, parent_row)
  for (nm in intersect(names(value), kids$field_name)) {
    if (!identical(value[[nm]], cur[[nm]])) {
      sub_row <- kids[kids$field_name == nm, , drop = FALSE]
      x <- update_amiga_node(x, sub_row, value[[nm]])
      cmap <- attr(x, "chunk_map")
      kids <- cmap[!is.na(cmap$parent_id) & cmap$parent_id == parent_row$node_id, , drop = FALSE]
    }
  }
  x
}

update_struct_list <- function(x, target_rows, value) {
  cmap <- attr(x, "chunk_map")
  file_type <- attr(x, "file_type")
  first <- target_rows[1L, , drop = FALSE]
  base_path <- sub("\\[.*$", "", first$path)
  
  elems <- cmap[
    !is.na(cmap$parent_id) &
      cmap$parent_id == first$parent_id &
      cmap$field_name == first$field_name &
      cmap$var_interpreter == "struct" &
      startsWith(cmap$path, paste0(base_path, "[")),
    , drop = FALSE
  ]
  
  # Restrict to the specific targeted element node_ids if element rows were passed
  if (all(target_rows$var_interpreter == "struct")) {
    elems <- elems[elems$node_id %in% target_rows$node_id, , drop = FALSE]
  }
  elems <- elems[order(elems$offset), , drop = FALSE]
  
  cur <- lapply(seq_len(nrow(elems)), function(i) {
    interpret_node(x, cmap, file_type, elems[i, , drop = FALSE])
  })
  if (length(cur) > 0L && is_uniform_record_list(cur)) {
    cur <- records_to_df(cur)
  }
  
  if (is.data.frame(value) && is.data.frame(cur)) {
    for (col in intersect(names(value), names(cur))) {
      v_new <- as.vector(value[[col]])
      v_old <- as.vector(cur[[col]])
      if (!identical(v_new, v_old)) {
        changed <- which(v_new != v_old | is.na(v_new) != is.na(v_old))
        kid_rows <- cmap[cmap$parent_id %in% elems$node_id & cmap$field_name == col, , drop = FALSE]
        kid_rows <- kid_rows[order(kid_rows$offset), , drop = FALSE]
        x <- update_amiga_node(x, kid_rows[changed, , drop = FALSE], v_new[changed])
        cmap <- attr(x, "chunk_map")
      }
    }
    return(x)
  }
  
  for (i in seq_len(min(length(value), nrow(elems)))) {
    if (!identical(value[[i]], cur[[i]])) {
      x <- update_amiga_node(x, elems[i, , drop = FALSE], value[[i]])
      cmap <- attr(x, "chunk_map")
    }
  }
  x
}

propagate_ancestor_sizes <- function(buf, cmap, parent_id, delta) {
  curr_id <- parent_id
  while (!is.na(curr_id)) {
    parent <- cmap[cmap$node_id == curr_id, , drop = FALSE]
    if (nrow(parent) != 1L) break
    
    # Check both children of `parent` (e.g., LineLength inside amiga_basic_line)
    # and siblings of `parent` (e.g., ChunkSize next to ChunkData)
    candidates <- cmap[
      !is.na(cmap$parent_id) &
        (cmap$parent_id == parent$node_id | cmap$parent_id == parent$parent_id),
      , drop = FALSE
    ]
    size_sib <- candidates[candidates$field_name %in% c("LineLength", "ChunkSize"), , drop = FALSE]
    if (nrow(size_sib) == 1L) {
      old_val <- cpp_decode_chunk(
        raw_vec            = buf,
        offset             = size_sib$offset[1L],
        byte_length        = size_sib$byte_length[1L],
        var_interpreter    = size_sib$var_interpreter[1L],
        is_variable_length = FALSE,
        context            = NULL
      )
      new_raw <- cpp_encode_chunk(
        val         = as.numeric(old_val) + delta,
        amiga_type  = size_sib$var_interpreter[1L],
        byte_length = size_sib$byte_length[1L],
        context     = NULL
      )
      buf <- splice_bytes(buf, size_sib$offset[1L], size_sib$byte_length[1L], new_raw)
    }
    curr_id <- parent$parent_id[1L]
  }
  buf
}

# Evaluate declarative size_field side effect (e.g. "expr:root$SampleInfo[i]$Length = new_bytes / 2")
apply_size_side_effect <- function(rule, target_row, new_len, cmap) {
  sf <- if ("size_field" %in% names(rule)) trimws(rule$size_field[1L]) else ""
  if (!nzchar(sf) || !grepl("=", sf, fixed = TRUE)) return(NULL)
  parts <- trimws(strsplit(sub("^expr:", "", sf), "=", fixed = TRUE)[[1L]])
  idx_m <- regmatches(target_row$path[1L], regexpr("\\[[0-9]+\\]", target_row$path[1L]))
  lhs_path <- gsub("\\$", "/", parts[1L])
  if (length(idx_m) == 1L) lhs_path <- sub("[i]", idx_m, lhs_path, fixed = TRUE)
  s_row <- cmap[cmap$path == lhs_path, , drop = FALSE]
  if (nrow(s_row) != 1L) return(NULL)
  new_val <- eval(parse(text = parts[2L]), envir = list(new_bytes = new_len))
  list(row = s_row[1L, ], bytes = cpp_encode_chunk(new_val, s_row$var_interpreter[1L], s_row$byte_length[1L], NULL))
}
