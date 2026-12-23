# R/interpret.R

#' Interpret a mapped chunk or field from an amiga_raw object
#'
#' @param x An `"amiga_raw"` object.
#' @param target Character path (e.g. `"root/ModuleName"`), unique field name
#'   (e.g. `"ModuleName"`), or integer `node_id` from `chunk_map(x)`.
#' @param simplify Logical; if `TRUE` (default), uniform `struct_list` containers
#'   (such as ProTracker `SampleInfo[1..31]`) are simplified into a `data.frame`.
#' @param lookup Logical; if `TRUE` (default), integer codes are translated via
#'   `.lookup_lib` when `interpret_dependencies` specifies a lookup table.
#' @return A decoded `"amiga_val"` vector, `data.frame`, or `list`.
#' @export
interpret <- function(x, target, simplify = TRUE, lookup = TRUE) {
  validate_amiga_raw(x)
  cmap <- attr(x, "chunk_map", exact = TRUE)
  file_type <- attr(x, "file_type", exact = TRUE)
  
  node_row <- resolve_target_node(cmap, target)
  interpret_node(x, cmap, file_type, node_row, simplify = simplify, lookup = lookup)
}

# Resolves integer node_id, exact path, or unambiguous field_name to a single chunk_map row
resolve_target_node <- function(cmap, target) {
  if (is.numeric(target) && length(target) == 1L) {
    row <- cmap[cmap$node_id == as.integer(target), , drop = FALSE]
    if (nrow(row) == 0L) stop("No chunk found with node_id = ", target, call. = FALSE)
    return(row[1L, ])
  }
  
  if (!is.character(target) || length(target) != 1L || !nzchar(target)) {
    stop("`target` must be a non-empty character path/field name or integer node_id.", call. = FALSE)
  }
  
  # 1. Exact path match (e.g. "root/ModuleName" or "root/SampleInfo[1]/Name")
  exact <- cmap[cmap$path == target, , drop = FALSE]
  if (nrow(exact) == 1L) return(exact[1L, ])
  
  # 2. Check if target matches a struct_list group name (e.g. "SampleInfo" or "root/SampleInfo")
  prefix <- if (grepl("^root/", target)) paste0(target, "[") else paste0("root/", target, "[")
  list_elems <- cmap[startsWith(cmap$path, prefix) & !grepl("/", substring(cmap$path, nchar(prefix))), , drop = FALSE]
  if (nrow(list_elems) > 0L) {
    # Return synthetic descriptor representing the struct_list group
    return(data.frame(
      node_id         = NA_integer_,
      parent_id       = list_elems$parent_id[1L],
      index           = NA_integer_,
      path            = sub("\\[$", "", prefix),
      chunk_type      = list_elems$chunk_type[1L],
      field_name      = list_elems$field_name[1L],
      offset          = list_elems$offset[1L],
      byte_length     = sum(list_elems$byte_length + list_elems$pad_bytes),
      pad_bytes       = 0,
      var_interpreter = "struct_list",
      stringsAsFactors = FALSE
    ))
  }
  
  # 3. Unambiguous field_name match (prefer direct child of root if unique)
  by_name <- cmap[cmap$field_name == target, , drop = FALSE]
  if (nrow(by_name) == 1L) return(by_name[1L, ])
  if (nrow(by_name) > 1L) {
    root_match <- by_name[!is.na(by_name$parent_id) & by_name$parent_id == 1L, , drop = FALSE]
    if (nrow(root_match) == 1L) return(root_match[1L, ])
    stop(
      "Ambiguous field name '", target, "' matches ", nrow(by_name),
      " nodes. Specify full path (e.g. '", by_name$path[1L], "').",
      call. = FALSE
    )
  }
  
  stop("Chunk or field not found: '", target, "'.", call. = FALSE)
}

interpret_node <- function(x, cmap, file_type, node_row, simplify = TRUE, lookup = TRUE) {
  interp_type <- node_row$var_interpreter
  
  # Case A: struct_list group (e.g. SampleInfo[1..31] or IFF Chunks[1..N])
  if (interp_type == "struct_list") {
    prefix <- paste0(node_row$path, "[")
    elems <- cmap[
      cmap$parent_id == node_row$parent_id &
        cmap$field_name == node_row$field_name &
        startsWith(cmap$path, prefix),
      , drop = FALSE
    ]
    items <- lapply(seq_len(nrow(elems)), function(i) {
      interpret_node(x, cmap, file_type, elems[i, ], simplify = simplify, lookup = lookup)
    })
    
    if (simplify && length(items) > 0L && is_uniform_record_list(items)) {
      return(records_to_df(items))
    }
    items <-
      structure(
        items,
        chunk_type = node_row$chunk_type,
        field_name = node_row$field_name,
        path       = node_row$path,
        class      = c("amiga_struct_list", "list")
      )
    return(items)
  }
  
  # Case B: single struct container (e.g. root, SampleInfo[1], ChunkData)
  if (interp_type == "struct") {
    children <- cmap[!is.na(cmap$parent_id) & cmap$parent_id == node_row$node_id, , drop = FALSE]
    if (nrow(children) == 0L) return(list())
    
    is_indexed <- grepl("\\[[0-9]+\\]$", children$path)
    out <- list()
    seen_groups <- character(0)
    
    for (i in seq_len(nrow(children))) {
      fname <- children$field_name[i]
      if (is_indexed[i]) {
        if (fname %in% seen_groups) next
        seen_groups <- c(seen_groups, fname)
        grp <- children[is_indexed & children$field_name == fname, , drop = FALSE]
        synth <- data.frame(
          node_id          = NA_integer_,
          parent_id        = node_row$node_id,
          index            = NA_integer_,
          path             = sub("\\[[0-9]+\\]$", "", grp$path[1L]),
          chunk_type       = grp$chunk_type[1L],
          field_name       = fname,
          offset           = grp$offset[1L],
          byte_length      = sum(grp$byte_length + grp$pad_bytes),
          pad_bytes        = 0,
          var_interpreter  = "struct_list",
          stringsAsFactors = FALSE
        )
        out[[fname]] <- interpret_node(x, cmap, file_type, synth, simplify = simplify, lookup = lookup)
      } else {
        out[[fname]] <- interpret_node(x, cmap, file_type, children[i, ], simplify = simplify, lookup = lookup)
      }
    }
    return(out)
  }
  
  # Case C: leaf field -> decode bytes via C++ codec_bridge
  rule <- .format_lib[
    .format_lib$file_type == file_type &
      .format_lib$chunk_type == node_row$chunk_type &
      .format_lib$field_name == node_row$field_name,
    , drop = FALSE
  ]
  is_var <- nrow(rule) == 1L && startsWith(rule$byte_length[1L], "expr:")
  
  deps <- if (nrow(rule) == 1L && nzchar(rule$interpret_dependencies[1L])) {
    parse_dependencies(rule$interpret_dependencies[1L])
  } else {
    character(0)
  }
  stage <- if ("stage" %in% names(deps)) deps[["stage"]] else "post"
  
  ctx <- if (identical(stage, "pre")) {
    build_decode_context(x, cmap, node_row, rule, deps)
  } else {
    NULL
  }
  
  val <- cpp_decode_chunk(
    raw_vec            = as.raw(x),
    offset             = node_row$offset,
    byte_length        = node_row$byte_length,
    var_interpreter    = interp_type,
    is_variable_length = is_var,
    context            = ctx
  )
  
  # Apply lookup table after C++ decode when configured as stage=post
  if (lookup && identical(stage, "post") && "table" %in% names(deps)) {
    mode   <- if ("mode"   %in% names(deps)) deps[["mode"]]   else "singular"
    group1 <- if ("group1" %in% names(deps)) deps[["group1"]] else NULL
    group2 <- if ("group2" %in% names(deps)) deps[["group2"]] else NULL
    tables <- unname(deps[names(deps) == "table"])
    val <- apply_lookup(val, table_name = tables, mode = mode, group1 = group1, group2 = group2)
  }
  
  attr(val, "node_id") <- node_row$node_id
  attr(val, "path")    <- node_row$path
  val
}

build_decode_context <- function(x, cmap, node_row, rule, deps) {
  if (nrow(rule) != 1L) return(NULL)
  ctx <- list()
  
  if ("table" %in% names(deps)) {
    tbl_key <- deps[["table"]]
    if (grepl(":", tbl_key, fixed = TRUE)) {
      parts <- strsplit(tbl_key, ":", fixed = TRUE)[[1L]]
      sub <- .lookup_lib[
        .lookup_lib$chunk_type == parts[1L] &
          .lookup_lib$field_name == parts[2L],
        , drop = FALSE
      ]
    } else {
      sub <- .lookup_lib[
        .lookup_lib$field_name == tbl_key,
        , drop = FALSE
      ]
    }
    
    ctx$lookup <- sub
  }
  
  wanted <- unname(deps[names(deps) == "field"])
  if (length(wanted) > 0L) {
    raw_bytes <- as.raw(x)
    fields <- stats::setNames(vector("list", length(wanted)), wanted)
    # Helper to collect ancestor node_ids of node_row (from closest parent up to root)
    ancestors <- integer(0)
    curr_pid <- node_row$parent_id
    while (!is.na(curr_pid) && curr_pid > 0L) {
      ancestors <- c(ancestors, curr_pid)
      curr_pid <- cmap$parent_id[cmap$node_id == curr_pid][1L]
    }
    
    # Extract current 1-based list index from node_row$path (e.g. "root/Samples[3]/Sample" -> 3)
    idx_match <- regmatches(node_row$path, regexpr("\\[[0-9]+\\]", node_row$path))
    cur_idx <- if (length(idx_match) == 1L) as.integer(gsub("\\[|\\]", "", idx_match)) else NA_integer_
    
    for (fname in wanted) {
      # Handle "Container[i]$Field" or "Chunk$Field" paths
      if (grepl("$", fname, fixed = TRUE)) {
        parts <- strsplit(fname, "$", fixed = TRUE)[[1L]]
        parent_spec <- parts[1L]
        leaf_name   <- parts[2L]
        if (grepl("\\[i\\]$", parent_spec) && !is.na(cur_idx)) {
          base_grp <- sub("\\[i\\]$", "", parent_spec)
          target_path <- paste0("root/", base_grp, "[", cur_idx, "]/", leaf_name)
          f_rows <- cmap[cmap$path == target_path, , drop = FALSE]
        } else {
          f_rows <- cmap[
            cmap$field_name == leaf_name &
              (cmap$chunk_type == parent_spec | grepl(paste0("/", parent_spec, "(\\[|/|$)"), cmap$path)),
            , drop = FALSE
          ]
        }
        if (nrow(f_rows) >= 1L) {
          ctx[[leaf_name]] <- interpret_node(x, cmap, attr(x, "file_type"), f_rows[1L, , drop = FALSE])
        }
        next
      }
      
      # Existing bare field_name / chunk_type raw-slice lookup (for amiga_basic_tokens, anim_dlta, etc.)
      f_rows <- cmap[
        (cmap$field_name == fname | (cmap$chunk_type == fname & cmap$field_name == "ChunkData")) &
          cmap$byte_length > 0L,
        , drop = FALSE
      ]
      if (nrow(f_rows) == 1L) {
        s <- f_rows$offset[1L] + 1L
        e <- f_rows$offset[1L] + f_rows$byte_length[1L]
        fields[[fname]] <- raw_bytes[s:e]
      } else if (nrow(f_rows) > 1L) {
        slices <- lapply(seq_len(nrow(f_rows)), function(r) {
          s <- f_rows$offset[r] + 1L
          e <- f_rows$offset[r] + f_rows$byte_length[r]
          raw_bytes[s:e]
        })
        attr(slices, "node_ids") <- as.integer(f_rows$node_id)
        fields[[fname]] <- slices
      }
    }
    
    ctx$fields <- fields
  }

  extra_keys <- setdiff(names(deps), c("table", "field", "stage", "mode"))
  for (k in extra_keys) {
    ctx[[k]] <- deps[[k]]
  }
  
  ctx$node_id <- as.integer(node_row$node_id)
  if (length(ctx) == 0L) NULL else ctx
}

is_uniform_record_list <- function(items) {
  if (!all(vapply(items, is.list, logical(1L)))) return(FALSE)
  first_names <- names(items[[1L]])
  if (is.null(first_names) || length(first_names) == 0L) return(FALSE)
  
  all(vapply(items, function(el) {
    identical(names(el), first_names) &&
      all(vapply(el, function(col) is.atomic(col) && length(col) == 1L, logical(1L)))
  }, logical(1L)))
}

records_to_df <- function(items) {
  col_names <- names(items[[1L]])
  cols <- lapply(col_names, function(nm) {
    vals <- lapply(items, `[[`, nm)
    vec <- unlist(vals, use.names = FALSE)
    # Preserve amiga_type attribute on columns for downstream inspection
    attr(vec, "amiga_type") <- attr(vals[[1L]], "amiga_type", exact = TRUE)
    vec
  })
  names(cols) <- col_names
  as.data.frame(cols, stringsAsFactors = FALSE)
}
