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

apply_struct_list_size_effects <- function(rule, raw_bytes, cmap, file_type, old_count, new_count) {
  sf <- if ("size_field" %in% names(rule)) trimws(sub("^expr:", "", rule$size_field[1L])) else ""
  if (is.na(sf) || !nzchar(sf) || old_count == new_count) return(raw_bytes)
  stmts <- trimws(strsplit(sf, ";", fixed = TRUE)[[1L]])
  for (stmt in stmts[nzchar(stmts)]) {
    eq_pos <- regexpr("(?<![=!<>])=(?!=)", stmt, perl = TRUE)[1L]
    if (is.na(eq_pos) || eq_pos < 1L) next
    lhs_raw <- trimws(substr(stmt, 1L, eq_pos - 1L))
    rhs_raw <- trimws(substr(stmt, eq_pos + 1L, nchar(stmt)))
    env <- list(old_count = old_count, new_count = new_count)
    root_rows <- cmap[!is.na(cmap$parent_id) & cmap$parent_id %in% c(1L, 2L) & cmap$byte_length > 0L & !cmap$var_interpreter %in% c("struct", "struct_list"), , drop = FALSE]
    for (r in seq_len(nrow(root_rows))) {
      env[[root_rows$field_name[r]]] <- cpp_decode_chunk(raw_bytes, root_rows$offset[r], root_rows$byte_length[r], root_rows$var_interpreter[r], FALSE, NULL)
    }
    env$root <- env
    rhs_val <- eval(parse(text = rhs_raw), envir = env)
    lhs <- sub("^root\\$", "", lhs_raw)
    m <- regexec("^([A-Za-z0-9_]+)\\[(.+)\\]$", lhs)
    parts <- regmatches(lhs, m)[[1L]]
    if (length(parts) == 3L) {
      f_row <- find_top_field(cmap, parts[2L])
      idx <- as.integer(eval(parse(text = parts[3L]), envir = env))
      cur_vec <- env[[parts[2L]]]
      cur_vec[idx] <- rhs_val
      if (new_count < old_count) cur_vec[cur_vec >= new_count] <- max(0L, new_count - 1L)
      enc <- cpp_encode_chunk(cur_vec, f_row$var_interpreter[1L], f_row$byte_length[1L], NULL)
      raw_bytes <- splice_bytes(raw_bytes, f_row$offset[1L], f_row$byte_length[1L], enc)
    } else {
      f_row <- find_top_field(cmap, lhs)
      if (nrow(f_row) == 1L) {
        enc <- cpp_encode_chunk(rhs_val, f_row$var_interpreter[1L], f_row$byte_length[1L], NULL)
        raw_bytes <- splice_bytes(raw_bytes, f_row$offset[1L], f_row$byte_length[1L], enc)
      }
    }
  }
  raw_bytes
}

encode_leaf_field <- function(obj, tbl, row, rec, is_last = NULL) {
  fname <- row$field_name[1L]
  val <- if (is.list(rec) && fname %in% names(rec)) rec[[fname]] else NULL
  if (nzchar(row$struct_type[1L])) {
    return(encode_struct_element(obj, tbl, row$file_type[1L], row$struct_type[1L], val))
  }
  
  deps <- if (nzchar(row$interpret_dependencies[1L])) {
    parse_dependencies(row$interpret_dependencies[1L])
  } else {
    character(0)
  }
  stg <- if ("stage" %in% names(deps)) deps[["stage"]] else "post"
  
  if (identical(stg, "post") && "table" %in% names(deps)) {
    val <- reverse_lookup(
      val,
      deps[["table"]],
      if ("mode" %in% names(deps)) deps[["mode"]] else "singular"
    )
  }
  
  ctx <- if (identical(stg, "pre")) {
    dummy_node <- data.frame(
      node_id = NA_integer_,
      parent_id = NA_integer_,
      chunk_type = row$chunk_type[1L],
      field_name = fname,
      offset = 0L,
      byte_length = NA_real_,
      stringsAsFactors = FALSE
    )
    build_decode_context(obj, tbl, dummy_node, row, deps)
  } else {
    NULL
  }
  if (!is.null(ctx) && !is.null(is_last)) ctx$is_last <- isTRUE(is_last)
  
  blen <- if (startsWith(row$byte_length[1L], "expr:")) {
    NA_real_
  } else {
    suppressWarnings(as.numeric(row$byte_length[1L]))
  }
  
  enc <- cpp_encode_chunk(val, row$var_interpreter[1L], blen, ctx)
  if (is.list(enc) && !is.raw(enc)) {
    res <- enc[["value"]][[1L]]
    extra_nms <- setdiff(names(enc), c("value", "value_node_ids"))
    if (length(extra_nms) > 0L) {
      attr(res, "extra_edits") <- enc[extra_nms]
    }
    return(res)
  }
  enc
}

encode_derived_size <- function(sub, k, payload_n, rec) {
  fname <- sub$field_name[k]
  val <- rec[[fname]]
  
  if (is.null(val)) {
    siblings <- sub[-k, , drop = FALSE]
    
    # 1. Check sibling size_field assignments: "expr:<fname> = <formula>"
    sf_pat <- paste0("^expr:\\s*", fname, "\\s*=")
    sf_hits <- grep(sf_pat, siblings$size_field)
    if (length(sf_hits) > 0L) {
      rhs <- sub(sf_pat, "", siblings$size_field[sf_hits[1L]])
      val <- eval(parse(text = rhs), envir = list(new_bytes = payload_n))
    } else {
      # 2. Check sibling byte_length expressions: "expr:<fname> [+- offset]"
      bl_pat <- paste0("^expr:\\s*", fname, "(?:\\s*([+-])\\s*([0-9]+))?\\s*$")
      for (bl in siblings$byte_length) {
        m <- regexec(bl_pat, bl)
        parts <- regmatches(bl, m)[[1L]]
        if (length(parts) >= 1L && nzchar(parts[1L])) {
          op <- if (length(parts) >= 2L) parts[2L] else ""
          off <- if (length(parts) >= 3L && nzchar(parts[3L])) as.numeric(parts[3L]) else 0
          val <- if (identical(op, "-")) {
            payload_n + off
          } else if (identical(op, "+")) {
            payload_n - off
          } else {
            payload_n
          }
          break
        }
      }
    }
  }
  
  blen <- suppressWarnings(as.numeric(sub$byte_length[k]))
  cpp_encode_chunk(val, sub$var_interpreter[k], blen, NULL)
}

encode_struct_element <- function(obj, tbl, ft, st, rec, is_last = NULL) {
  sub <- .format_lib[.format_lib$file_type == ft & .format_lib$chunk_type == st, , drop = FALSE]
  parts <- vector("list", nrow(sub))
  extras <- list()
  for (k in seq_len(nrow(sub))) {
    if (sub$mutability[k] != "derived") {
      p <- encode_leaf_field(obj, tbl, sub[k, ], rec, is_last = is_last)
      ex <- attr(p, "extra_edits", exact = TRUE)
      if (!is.null(ex)) extras[names(ex)] <- ex
      parts[[k]] <- p
    }
  }
  for (k in seq_len(nrow(sub))) {
    if (sub$mutability[k] == "derived") {
      parts[[k]] <- encode_derived_size(sub, k, sum(lengths(parts)), rec)
    }
  }
  out <- unlist(parts, use.names = FALSE)
  if (length(extras) > 0L) attr(out, "extra_edits") <- extras
  out
}

gather_edits <- function(x, cmap, ftype, rows, val, is_last = NULL) {
  pid <- rows$parent_id[1L]
  parent_ct <- if (is.na(pid) || pid <= 1L) "file_body" else cmap$chunk_type[cmap$node_id == pid][1L]
  spec <- .format_lib[.format_lib$file_type == ftype & .format_lib$chunk_type == parent_ct & .format_lib$field_name == rows$field_name[1L], , drop = FALSE]
  is_list_field <- (nrow(spec) == 1L && identical(spec$var_interpreter[1L], "struct_list")) ||
    identical(rows$var_interpreter[1L], "struct_list") || nrow(rows) > 1L
  
  if (is_list_field) return(gather_list_edits(x, cmap, ftype, rows, val))
  if (identical(rows$var_interpreter[1L], "struct")) return(gather_struct_edits(x, cmap, ftype, rows[1L, ], val))
  make_leaf_patch(x, cmap, ftype, rows, val, is_last = is_last)
}

gather_struct_edits <- function(x, cmap, ftype, parent_row, val, is_last = NULL) {
  kids <- cmap[!is.na(cmap$parent_id) & cmap$parent_id == parent_row$node_id, , drop = FALSE]
  if (nrow(kids) == 1L && kids$field_name[1L] %in% names(val)) {
    return(gather_edits(x, cmap, ftype, kids[1L, , drop = FALSE], val[[kids$field_name[1L]]], is_last = is_last))
  }
  cur <- interpret_node(x, cmap, ftype, parent_row)
  unlist(lapply(intersect(names(val), kids$field_name), function(nm) {
    if (identical(val[[nm]], cur[[nm]])) list() else gather_edits(x, cmap, ftype, kids[kids$field_name == nm, , drop = FALSE], val[[nm]], is_last = is_last)
  }), recursive = FALSE)
}

update_amiga_node <- function(obj, rows, val) {
  buf <- as.raw(obj); tbl <- attr(obj, "chunk_map"); ft <- attr(obj, "file_type")
  edits <- gather_edits(obj, tbl, ft, rows, val)
  resize_info <- attr(edits, "resize")
  if (length(edits) > 0L) {
    for (ed in edits[order(vapply(edits, `[[`, numeric(1L), "offset"), decreasing = TRUE)]) {
      buf <- splice_bytes(buf, ed$offset, ed$old_len, ed$new_bytes)
      delta <- length(ed$new_bytes) - ed$old_len
      if (delta != 0L) buf <- propagate_ancestor_sizes(buf, tbl, ed$parent_id, delta)
    }
  }
  if (!is.null(resize_info)) {
    buf <- apply_struct_list_size_effects(resize_info$rule, buf, tbl, ft, resize_info$old_count, resize_info$new_count)
  }
  map_raw_data(buf, ft, attr(obj, "source_path"))
}

coerce_atomic_list <- function(val, ft, st) {
  sub <- .format_lib[
    trimws(.format_lib$file_type) == trimws(ft) &
      trimws(.format_lib$chunk_type) == trimws(st),
    , drop = FALSE
  ]
  ed_cols <- trimws(sub$field_name[!is.na(sub$mutability) & trimws(sub$mutability) == "editable"])
  if (length(ed_cols) == 1L) {
    lapply(as.list(val), function(v) stats::setNames(list(v), ed_cols))
  } else {
    as.list(val)
  }
}

order_list_patches <- function(add_patches, mod_patches, del_patches) {
  c(add_patches, mod_patches, del_patches)
}

attach_last_flag <- function(ctx, is_last) {
  if (!is.null(ctx) && !is.null(is_last)) ctx$is_last <- isTRUE(is_last)
  ctx
}

gather_list_edits <- function(obj, tbl, ft, rows, val) {
  elems <- tbl[!is.na(tbl$parent_id) & tbl$parent_id == rows$parent_id[1L] & tbl$field_name == rows$field_name[1L] & tbl$var_interpreter == "struct", , drop = FALSE]
  elems <- elems[order(elems$offset), , drop = FALSE]
  if (all(rows$var_interpreter == "struct")) elems <- elems[elems$node_id %in% rows$node_id, , drop = FALSE]
  st <- if (nrow(elems) > 0L) elems$chunk_type[1L] else rows$struct_type[1L]
  # Core atomic-coercion & empty-list fallback pattern
  if (is.atomic(val) && !is.null(val)) {
    val <- coerce_atomic_list(val, ft, st)
  }
  
  if (is.data.frame(val)) {
    cur <- records_to_df(lapply(seq_len(nrow(elems)), function(i) interpret_node(obj, tbl, ft, elems[i, , drop = FALSE])))
    return(unlist(lapply(intersect(names(val), names(cur)), function(col) {
      v_new <- as.vector(val[[col]]); v_old <- as.vector(cur[[col]])
      changed <- which(v_new != v_old | is.na(v_new) != is.na(v_old))
      if (length(changed) == 0L) return(list())
      krows <- tbl[tbl$parent_id %in% elems$node_id & tbl$field_name == col, , drop = FALSE]
      make_leaf_patch(obj, tbl, ft, krows[order(krows$offset), , drop = FALSE][changed, , drop = FALSE], v_new[changed])
    }), recursive = FALSE))
  }
  add_patches <- list()
  if (length(val) > nrow(elems)) {
    new_items <- lapply((nrow(elems) + 1L):length(val), function(j) encode_struct_element(obj, tbl, ft, st, val[[j]], is_last = (j == length(val))))
    add_patches <- list(list(
      parent_id = elems$parent_id[1L],
      offset = elems$offset[nrow(elems)] + elems$byte_length[nrow(elems)] + elems$pad_bytes[nrow(elems)],
      old_len = 0L,
      new_bytes = unlist(new_items, use.names = FALSE)
    ))
    for (item in new_items) {
      ex <- attr(item, "extra_edits", exact = TRUE)
      for (nm in names(ex)) {
        row <- tbl[tbl$field_name == nm, , drop = FALSE]
        if (nrow(row) == 1L) {
          add_patches[[length(add_patches) + 1L]] <- list(
            parent_id = row$parent_id[1L],
            offset = row$offset[1L],
            old_len = row$byte_length[1L],
            new_bytes = ex[[nm]]
          )
        }
      }
    }
  }
  
  mod_patches <- unlist(lapply(seq_len(min(nrow(elems), length(val))), function(i) gather_struct_edits(obj, tbl, ft, elems[i, , drop = FALSE], val[[i]], is_last = (i == length(val)))), recursive = FALSE)
  
  del_patches <- list()
  if (length(val) < nrow(elems)) {
    del_patches <- list(list(
      parent_id = elems$parent_id[1L],
      offset = elems$offset[length(val) + 1L],
      old_len = sum(elems$byte_length[(length(val) + 1L):nrow(elems)] + elems$pad_bytes[(length(val) + 1L):nrow(elems)]),
      new_bytes = raw(0)
    ))
  }
  
  edits <- c(add_patches, mod_patches, del_patches)
  if (length(val) != nrow(elems)) {
    pid <- elems$parent_id[1L]
    parent_ct <- if (is.na(pid) || pid <= 1L) "file_body" else tbl$chunk_type[tbl$node_id == pid][1L]
    spec <- .format_lib[.format_lib$file_type == ft & .format_lib$chunk_type == parent_ct & .format_lib$field_name == elems$field_name[1L], , drop = FALSE]
    attr(edits, "resize") <- list(rule = spec, old_count = nrow(elems), new_count = length(val))
  }
  edits
}

make_leaf_patch <- function(obj, tbl, ft, nodes, val, is_last = NULL) {
  spec <- .format_lib[.format_lib$file_type == ft & .format_lib$chunk_type == nodes$chunk_type[1L] & .format_lib$field_name == nodes$field_name[1L], , drop = FALSE]
  if (nrow(spec) == 1L && spec$mutability[1L] %in% c("immutable", "derived")) stop(sprintf("Field '%s' is %s and cannot be modified.", nodes$field_name[1L], spec$mutability[1L]), call. = FALSE)
  deps <- if (nrow(spec) == 1L && nzchar(spec$interpret_dependencies[1L])) parse_dependencies(spec$interpret_dependencies[1L]) else character(0)
  stg <- if ("stage" %in% names(deps)) deps[["stage"]] else "post"
  if (identical(stg, "post") && "table" %in% names(deps)) val <- reverse_lookup(val, deps[["table"]], if ("mode" %in% names(deps)) deps[["mode"]] else "singular")
  ctx <- if (identical(stg, "pre")) build_decode_context(obj, tbl, nodes[1L, ], spec, deps) else NULL
  if (!is.null(ctx) && !is.null(is_last)) ctx$is_last <- isTRUE(is_last)
  if (!is.null(ctx)) ctx$target_node_ids <- as.integer(nodes$node_id)
  enc <- cpp_encode_chunk(val, nodes$var_interpreter[1L], if (nrow(spec) == 1L && startsWith(spec$byte_length[1L], "expr:")) NA_real_ else as.numeric(nodes$byte_length[1L]), ctx)
  chunks <- if (is.list(enc) && !is.raw(enc)) enc[["value"]] else list(enc)
  if (is.list(enc) && !is.raw(enc) && "value_node_ids" %in% names(enc)) nodes <- tbl[match(enc[["value_node_ids"]], tbl$node_id), , drop = FALSE]
  out <- lapply(seq_len(nrow(nodes)), function(idx) list(parent_id = nodes$parent_id[idx], offset = nodes$offset[idx], old_len = nodes$byte_length[idx], new_bytes = chunks[[idx]]))
  if (is.list(enc) && !is.raw(enc)) for (nm in setdiff(names(enc), c("value", "value_node_ids"))) { r <- tbl[tbl$field_name == nm, , drop = FALSE]; if (nrow(r) == 1L) out[[length(out) + 1L]] <- list(parent_id = r$parent_id[1L], offset = r$offset[1L], old_len = r$byte_length[1L], new_bytes = enc[[nm]]) }
  for (idx in seq_len(nrow(nodes))) { se <- apply_size_side_effect(spec, nodes[idx, , drop = FALSE], length(chunks[[idx]]), tbl); if (!is.null(se)) out[[length(out) + 1L]] <- list(parent_id = se$row$parent_id, offset = se$row$offset, old_len = se$row$byte_length, new_bytes = se$bytes) }
  out
}

find_top_field <- function(tbl, name) {
  sub <- tbl[!is.na(tbl$parent_id) & tbl$field_name == name & tbl$byte_length > 0L, , drop = FALSE]
  sub[order(sub$parent_id), , drop = FALSE][1L, , drop = FALSE]
}
