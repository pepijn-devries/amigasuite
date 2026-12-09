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

apply_lookup <- function(val, table_name, mode = "singular", group1 = NULL, group2 = NULL) {
  if (!exists(".lookup_lib", inherits = TRUE) || !is.data.frame(.lookup_lib)) {
    attr(val, "lookup_table") <- table_name
    return(val)
  }
  tbl <- .lookup_lib[.lookup_lib$field_name == table_name, , drop = FALSE]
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
