# R/lookup.R

parse_dependencies <- function(dep_str) {
  if (is.null(dep_str) || is.na(dep_str) || !nzchar(dep_str)) {
    return(character(0))
  }
  parts <- strsplit(dep_str, "\\|", fixed = FALSE)[[1L]]
  kv <- strsplit(parts, ":", fixed = TRUE)
  keys <- vapply(kv, `[`, character(1L), 1L)
  vals <- vapply(kv, function(p) paste(p[-1L], collapse = ":"), character(1L))
  stats::setNames(vals, keys)
}

# Unsigned 32-bit bitwise AND using R's double precision (avoids 32-bit signed NA overflow)
u32_and <- function(a, b) {
  a <- as.numeric(a) %% 0x100000000
  b <- as.numeric(b) %% 0x100000000
  lo <- bitwAnd(as.integer(a %% 0x10000), as.integer(b %% 0x10000))
  hi <- bitwAnd(as.integer(floor(a / 0x10000)), as.integer(floor(b / 0x10000)))
  (as.numeric(hi) * 0x10000) + (as.numeric(lo) %% 0x10000)
}

u32_or <- function(a, b) {
  lo <- bitwOr(as.integer(a %% 0x10000), as.integer(b %% 0x10000))
  hi <- bitwOr(as.integer(floor(a / 0x10000)), as.integer(floor(b / 0x10000)))
  (as.numeric(hi) * 0x10000) + (as.numeric(lo) %% 0x10000)
}

resolve_lookup_rows <- function(tables, g1 = NULL, g2 = NULL) {
  keys <- trimws(unlist(strsplit(tables, ",", fixed = TRUE)))
  rows <- do.call(rbind, lapply(keys, function(k) {
    if (grepl(":", k, fixed = TRUE)) {
      parts <- strsplit(k, ":", fixed = TRUE)[[1L]]
      .lookup_lib[.lookup_lib$chunk_type == parts[1L] & .lookup_lib$field_name == parts[2L], , drop = FALSE]
    } else {
      .lookup_lib[.lookup_lib$field_name == k, , drop = FALSE]
    }
  }))
  if (is.null(rows)) rows <- .lookup_lib[0L, , drop = FALSE]
  if (!is.null(g1)) rows <- rows[is.na(rows$group1) | !nzchar(rows$group1) | rows$group1 %in% g1, , drop = FALSE]
  if (!is.null(g2)) rows <- rows[is.na(rows$group2) | !nzchar(rows$group2) | rows$group2 %in% g2, , drop = FALSE]
  rows
}


apply_lookup <- function(val, table_name, mode = "singular", group1 = NULL, group2 = NULL) {
  if (length(table_name) > 1L) {
    res <- stats::setNames(lapply(table_name, function(k) {
      r <- resolve_lookup_rows(k, group1, group2)
      m <- if (!is.null(r) && nrow(r) > 0L && all(r$bitmask == 0xFFFFFFFF)) "singular" else mode
      apply_lookup(val, k, mode = m, group1 = group1, group2 = group2)
    }), table_name)
    return(structure(res, raw_value = val, lookup_table = table_name, lookup_mode = mode,
                     amiga_type = attr(val, "amiga_type"), class = unique(c("amiga_lookup", "amiga_val", "list"))))
  }
  
  if (!exists(".lookup_lib", inherits = TRUE) || !is.data.frame(.lookup_lib)) {
    attr(val, "lookup_table") <- table_name
    return(val)
  }
  tbl <- resolve_lookup_rows(table_name, group1, group2)
  if (nrow(tbl) == 0L) {
    attr(val, "lookup_table") <- table_name
    return(val)
  }
  
  raw_nums <- as.numeric(val)
  masks <- if ("bitmask" %in% names(tbl)) tbl$bitmask else rep(0xFFFFFFFF, nrow(tbl))
  
  lvls <- unique(tbl$result)
  
  if (mode == "singular") {
    matched <- vapply(raw_nums, function(v) {
      hits <- which(u32_and(v, masks) == tbl$lookup_value)
      if (length(hits) == 0L) paste0("UNKNOWN(", v, ")") else tbl$result[hits[1L]]
    }, character(1L))
    out <- factor(matched, levels = unique(c(lvls, matched)))
  } else if (mode == "flags") {
    flag_masks <- ifelse(is.na(masks) | masks == 0xFFFFFFFF, tbl$lookup_value, masks)
    out <- lapply(raw_nums, function(v) {
      stats::setNames(u32_and(v, flag_masks) == tbl$lookup_value, tbl$result)
    })
    if (length(out) == 1L) out <- out[[1L]]
  } else if (mode == "multiple") {
    eff_masks <- ifelse(is.na(masks) | masks == 0xFFFFFFFF, tbl$lookup_value, masks)
    valid <- !(tbl$lookup_value == 0 & eff_masks == 0xFFFFFFFF)
    out <- lapply(raw_nums, function(v) {
      hits <- which(valid & (u32_and(v, eff_masks) == tbl$lookup_value))
      factor(tbl$result[hits], levels = lvls)
    })
    if (length(out) == 1L) out <- out[[1L]]
  } else if (mode == "closest") {
    matched <- vapply(raw_nums, function(v) {
      if (v <= 0) {
        zero_hit <- which(tbl$lookup_value == 0)
        return(if (length(zero_hit) > 0L) tbl$result[zero_hit[1L]] else paste0("UNKNOWN(", v, ")"))
      }
      pos_idx <- which(tbl$lookup_value > 0)
      if (length(pos_idx) == 0L) return(paste0("UNKNOWN(", v, ")"))
      best <- pos_idx[which.min(abs(log(tbl$lookup_value[pos_idx] / v)))]
      tbl$result[best]
    }, character(1L))
    out <- factor(matched, levels = unique(c(lvls, matched)))
  } else {
    out <- lapply(raw_nums, function(v) {
      hits <- which(u32_and(v, masks) == tbl$lookup_value)
      factor(tbl$result[hits], levels = lvls)
    })
    if (length(out) == 1L) out <- out[[1L]]
  }
  
  attr(out, "raw_value") <- val
  attr(out, "lookup_table") <- table_name
  attr(out, "lookup_mode") <- mode
  attr(out, "amiga_type") <- attr(val, "amiga_type")
  class(out) <- unique(c("amiga_lookup", "amiga_val", class(out)))
  out
}

encode_lut_val <- function(x, tables, mode = "singular", g1 = NULL, g2 = NULL) {
  if (is.numeric(x) || is.integer(x)) return(x)
  if (is.list(x) && length(tables) > 1L) {
    vals <- vapply(names(x), function(k) encode_lut_val(x[[k]], k, mode, g1, g2), numeric(1L))
    return(Reduce(u32_or, vals, init = 0))
  }
  # ... match labels against resolve_lookup_rows(tables, g1, g2) and fold with u32_or ...
}

reverse_lookup <- function(val, table_name, mode = "singular", group1 = NULL, group2 = NULL) {
  if (is.numeric(val) || is.integer(val)) return(val)
  if (is.list(val) && length(table_name) > 1L) {
    parts <- vapply(names(val), function(k) reverse_lookup(val[[k]], k, mode, group1, group2), numeric(1L))
    return(Reduce(u32_or, parts, init = 0))
  }
  if (is.factor(val)) val <- as.character(val)
  if (!is.character(val)) {
    stop("Expected character labels or numeric values for lookup field '", table_name, "'.", call. = FALSE)
  }
  sub <- resolve_lookup_rows(table_name, group1, group2)
  
  if (nrow(sub) == 0L) {
    stop("Unknown lookup table: '", table_name, "'.", call. = FALSE)
  }
  
  val_norm <- tolower(trimws(val))
  res_norm <- tolower(trimws(as.character(sub$result)))
  lut_norm <- tolower(trimws(as.character(sub$lookup_value)))
  
  # Match case-insensitively against result labels first, then against lookup_value strings
  idx <- match(val_norm, res_norm)
  unmatched <- is.na(idx)
  if (any(unmatched)) {
    idx[unmatched] <- match(val_norm[unmatched], lut_norm)
  }
  
  if (anyNA(idx)) {
    bad <- unique(val[is.na(idx)])
    stop(
      sprintf("Unknown label(s) for '%s': %s", table_name, paste(bad, collapse = ", ")),
      call. = FALSE
    )
  }
  
  if (mode %in% c("flags", "multiple")) {
    return(Reduce(u32_or, as.numeric(sub$lookup_value[idx]), init = 0))
  }
  
  out <- sub$lookup_value[idx]
  if (identical(mode, "singular") && length(out) != 1L) {
    stop(sprintf("Expected a single value for '%s', got %d.", table_name, length(out)), call. = FALSE)
  }
  out
}

get_lookup_table <- function(tbl_name) {
  if (grepl(":", tbl_name, fixed = TRUE)) {
    parts <- strsplit(tbl_name, ":", fixed = TRUE)[[1L]]
    .lookup_lib[
      .lookup_lib$chunk_type == parts[1L] & .lookup_lib$field_name == parts[2L],
      , drop = FALSE
    ]
  } else {
    .lookup_lib[.lookup_lib$field_name == tbl_name, , drop = FALSE]
  }
}
