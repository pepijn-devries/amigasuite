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
  rows <- .lookup_lib[.lookup_lib$field_name %in% keys, , drop = FALSE]
  if (!is.null(g1)) rows <- rows[is.na(rows$group1) | !nzchar(rows$group1) | rows$group1 %in% g1, , drop = FALSE]
  if (!is.null(g2)) rows <- rows[is.na(rows$group2) | !nzchar(rows$group2) | rows$group2 %in% g2, , drop = FALSE]
  rows
}

apply_lookup <- function(val, table_name, mode = "singular", group1 = NULL, group2 = NULL) {
  if (!exists(".lookup_lib", inherits = TRUE) || !is.data.frame(.lookup_lib)) {
    attr(val, "lookup_table") <- table_name
    return(val)
  }
  tbl <- resolve_lookup_rows(table_name, group1, group2)
  if (!is.null(group1) && "group1" %in% names(tbl)) {
    tbl <- tbl[tbl$group1 == group1, , drop = FALSE]
  }
  if (!is.null(group2) && "group2" %in% names(tbl)) {
    tbl <- tbl[tbl$group2 == group2, , drop = FALSE]
  }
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

reverse_lookup <- function(val, table_name, mode = "singular") {
  # Allow callers to pass raw numeric/integer values directly without labels
  if (is.numeric(val) || is.integer(val)) {
    return(val)
  }
  if (!is.character(val)) {
    stop("Expected character labels or numeric values for lookup field '", table_name, "'.", call. = FALSE)
  }
  tbl <- resolve_lookup_rows(table_name, group1, group2)
  
  sub <- .lookup_lib[tbl, , drop = FALSE]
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
  
  if (identical(mode, "flags")) {
    masks <- ifelse(is.na(sub$bitmask), sub$lookup_value, sub$bitmask)
    return(Reduce(bitwOr, as.integer(masks[idx]), init = 0L))
  }
  
  out <- sub$lookup_value[idx]
  if (identical(mode, "singular") && length(out) != 1L) {
    stop(sprintf("Expected a single value for '%s', got %d.", table_name, length(out)), call. = FALSE)
  }
  out
}
