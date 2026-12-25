parse_guess_bytes <- function(pat) {
  pat <- trimws(as.character(pat))
  if (startsWith(pat, "0x") || startsWith(pat, "0X")) {
    hex <- sub("^0[xX]", "", pat)
    if (nchar(hex) %% 2L != 0L) hex <- paste0("0", hex)
    idx <- seq(1L, nchar(hex), by = 2L)
    as.raw(strtoi(substring(hex, idx, idx + 1L), base = 16L))
  } else {
    charToRaw(pat)
  }
}

eval_guess_rule <- function(rule, raw_bytes, n, fname) {
  chk <- trimws(rule$check_type[1L])
  off <- suppressWarnings(as.integer(rule$offset[1L]))
  pat <- as.character(rule$pattern[1L])
  
  switch(
    chk,
    exact_size = n == as.integer(pat),
    min_size = n >= as.integer(pat),
    max_size = n <= as.integer(pat),
    size_mod = {
      parts <- as.integer(strsplit(pat, ":", fixed = TRUE)[[1L]])
      n >= parts[1L] && ((n - parts[1L]) %% parts[2L] == 0L)
    },
    bytes_eq = {
      target <- parse_guess_bytes(pat)
      len <- length(target)
      if (is.na(off) || off < 0L || off + len > n) return(FALSE)
      identical(raw_bytes[seq.int(off + 1L, off + len)], target)
    },
    bytes_in = {
      alts <- trimws(strsplit(pat, ",", fixed = TRUE)[[1L]])
      any(vapply(alts, function(a) {
        target <- parse_guess_bytes(a)
        len <- length(target)
        if (is.na(off) || off < 0L || off + len > n) return(FALSE)
        identical(raw_bytes[seq.int(off + 1L, off + len)], target)
      }, logical(1L)))
    },
    bytes_not_in = {
      alts <- trimws(strsplit(pat, ",", fixed = TRUE)[[1L]])
      !any(vapply(alts, function(a) {
        target <- parse_guess_bytes(a)
        len <- length(target)
        if (is.na(off) || off < 0L || off + len > n) return(FALSE)
        identical(raw_bytes[seq.int(off + 1L, off + len)], target)
      }, logical(1L)))
    },
    tail_bytes_eq = {
      target <- parse_guess_bytes(pat)
      len <- length(target)
      if (len > n) return(FALSE)
      identical(raw_bytes[seq.int(n - len + 1L, n)], target)
    },
    max_val = {
      if (is.na(off) || off < 0L || off + 1L > n) return(FALSE)
      as.integer(raw_bytes[off + 1L]) <= as.integer(pat)
    },
    min_val = {
      if (is.na(off) || off < 0L || off + 1L > n) return(FALSE)
      as.integer(raw_bytes[off + 1L]) >= as.integer(pat)
    },
    filename_regex = nzchar(fname) && grepl(pat, fname, perl = TRUE),
    FALSE
  )
}

guess_file_type <- function(raw_bytes, source_path = NULL) {
  n <- length(raw_bytes)
  if (n == 0L) return("unknown")
  sp <- source_path_string(source_path)
  fname <- if (!is.na(sp) && nzchar(sp)) basename(sp) else ""
  candidates <- unique(.guess_lib$file_type)
  keep <- vapply(candidates, function(ft) {
    ex_idx <- which(.guess_lib$file_type == ft & .guess_lib$action == "exclude")
    all(vapply(ex_idx, function(r) eval_guess_rule(.guess_lib[r, ], raw_bytes, n, fname), logical(1L)))
  }, logical(1L))
  candidates <- candidates[keep]
  if (length(candidates) == 0L) return("unknown")
  
  scores <- vapply(candidates, function(ft) {
    sc_idx <- which(.guess_lib$file_type == ft & .guess_lib$action == "score")
    sum(vapply(sc_idx, function(r) {
      if (eval_guess_rule(.guess_lib[r, ], raw_bytes, n, fname)) .guess_lib$points[r] else 0
    }, numeric(1L)))
  }, numeric(1L))
  
  for (ft in candidates[order(scores, decreasing = TRUE)]) {
    res <- tryCatch(
      cpp_map_file(raw_bytes, ft, .format_lib[.format_lib$file_type %in% c("common", ft), , drop = FALSE]),
      error = function(e) NULL
    )
    if (!is.null(res) && nrow(res) > 0L && max(res$offset + res$byte_length + res$pad_bytes) == n) {
      return(ft)
    }
  }
  "unknown"
}
