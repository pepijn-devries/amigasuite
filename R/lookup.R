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
  a <- as.numeric(a) %% 4294967296
  b <- as.numeric(b) %% 4294967296
  lo <- bitwAnd(as.integer(a %% 65536), as.integer(b %% 65536))
  hi <- bitwAnd(as.integer(floor(a / 65536)), as.integer(floor(b / 65536)))
  (as.numeric(hi) * 65536) + (as.numeric(lo) %% 65536)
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
  masks <- if ("bitmask" %in% names(tbl)) tbl$bitmask else rep(4294967295, nrow(tbl))
  
  if (mode == "singular") {
    out <- vapply(raw_nums, function(v) {
      hits <- which(u32_and(v, masks) == tbl$lookup_value)
      if (length(hits) == 0L) paste0("UNKNOWN(", v, ")") else tbl$result[hits[1L]]
    }, character(1L))
  } else {
    # Handles flags, multiple, and packed multi-nybble bitfields uniformly
    out <- lapply(raw_nums, function(v) {
      hits <- which(u32_and(v, masks) == tbl$lookup_value)
      tbl$result[hits]
    })
    if (length(out) == 1L) out <- out[[1L]]
  }
  
  attributes(out) <- c(
    attributes(val),
    list(
      raw_value    = val,
      lookup_table = table_name,
      lookup_mode  = mode
    )
  )
  out
}
