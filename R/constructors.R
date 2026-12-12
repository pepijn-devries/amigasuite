# R/constructors.R

#' Low-level constructor for amiga_raw objects
#'
#' @param x A `raw` vector containing the untouched file bytes.
#' @param chunk_map A `data.frame` of byte offsets and lengths produced by `cpp_map_file()`.
#' @param file_type Character scalar identifying the format (e.g. `"iff"`, `"tracker-module"`).
#' @param source_path Optional character scalar recording the origin file path.
#' @return An S3 object of class `c("amiga_<type>", "amiga_raw")`.
#' @keywords internal
new_amiga_raw <- function(x, chunk_map, file_type, source_path = NA_character_) {
  stopifnot(
    is.raw(x),
    is.data.frame(chunk_map),
    is.character(file_type),
    length(file_type) == 1L
  )
  
  classes <- build_amiga_classes(x, chunk_map, file_type)
  
  structure(
    x,
    chunk_map   = chunk_map,
    file_type   = file_type,
    source_path = as.character(source_path)[1L],
    class       = classes
  )
}

# Derives normalized S3 class hierarchy (including IFF FormType subtype if present)
build_amiga_classes <- function(x, chunk_map, file_type) {
  norm_type <- gsub("[^a-z0-9]+", "_", tolower(file_type))
  base_cls <- paste0("amiga_", norm_type)
  
  if (norm_type == "iff") {
    ft_row <- chunk_map[chunk_map$path == "root/FormType", , drop = FALSE]
    if (nrow(ft_row) == 1L && ft_row$byte_length == 4) {
      form_id <- rawToChar(x[(ft_row$offset + 1):(ft_row$offset + 4)])
      norm_form <- gsub("[^a-z0-9]+", "_", tolower(trimws(form_id)))
      if (nzchar(norm_form)) {
        return(c(paste0("amiga_iff_", norm_form), "amiga_iff", "amiga_raw"))
      }
    }
  }
  
  c(base_cls, "amiga_raw")
}

#' Validate structural invariants of an amiga_raw object
#'
#' @param x An object inheriting from `"amiga_raw"`.
#' @return Returns `x` invisibly if valid; otherwise throws an informative error.
#' @export
validate_amiga_raw <- function(x) {
  if (!inherits(x, "amiga_raw") || !is.raw(x)) {
    stop("`x` must be a raw vector with class 'amiga_raw'.", call. = FALSE)
  }
  
  cmap <- attr(x, "chunk_map", exact = TRUE)
  if (!is.data.frame(cmap)) {
    stop("`x` is missing a valid 'chunk_map' data.frame attribute.", call. = FALSE)
  }
  
  req_cols <- c(
    "node_id", "parent_id", "index", "path", "chunk_type",
    "field_name", "offset", "byte_length", "pad_bytes", "var_interpreter"
  )
  missing_cols <- setdiff(req_cols, names(cmap))
  if (length(missing_cols) > 0L) {
    stop(
      "chunk_map is missing required columns: ",
      paste(missing_cols, collapse = ", "),
      call. = FALSE
    )
  }
  
  if (nrow(cmap) > 0L) {
    end_bytes <- cmap$offset + cmap$byte_length + cmap$pad_bytes
    if (any(cmap$offset < 0) || any(end_bytes > length(x))) {
      stop("chunk_map contains byte ranges outside [0, length(x)].", call. = FALSE)
    }
  }
  
  invisible(x)
}

#' Read a classic Commodore Amiga file into an indexed raw object
#'
#' @param path Path to the binary file.
#' @param file_type Format identifier matching `.format_lib` (e.g., `"iff"`,
#'   `"tracker-module"`, `"system-configuration"`, `"font-contents"`, `"diskfont"`).
#' @return A validated S3 object inheriting from `"amiga_raw"`.
#' @export
read_amiga_raw <- function(path, file_type) {
  if (!file.exists(path)) {
    stop("File does not exist: ", path, call. = FALSE)
  }
  file_size <- file.info(path)$size
  raw_data <- readBin(path, what = "raw", n = file_size)
  map_raw_data(raw_data, file_type, normalizePath(path, mustWork = FALSE))
}

#' Write an amiga_raw object back to disk losslessly
#'
#' @param x An `"amiga_raw"` object.
#' @param path Destination file path.
#' @return Returns `path` invisibly.
#' @export
write_amiga_raw <- function(x, path) {
  validate_amiga_raw(x)
  writeBin(as.raw(x), con = path)
  invisible(path)
}

#' Extract the structural chunk map of an amiga_raw object
#'
#' @param x An `"amiga_raw"` object.
#' @return A `data.frame` mapping byte offsets and lengths.
#' @export
chunk_map <- function(x) {
  validate_amiga_raw(x)
  attr(x, "chunk_map", exact = TRUE)
}

map_raw_data <- function(raw_data, file_type, path, ...) {
  rules <- .format_lib[
    .format_lib$file_type %in% c(file_type, "common"), , drop = FALSE]
  if (nrow(rules) == 0L) {
    stop("Unknown file_type: '", file_type, "'.", call. = FALSE)
  }
  
  cmap <- cpp_map_file(raw_data, file_type, rules)
  obj <- new_amiga_raw(
    x           = raw_data,
    chunk_map   = cmap,
    file_type   = file_type,
    source_path = path
  )
  validate_amiga_raw(obj)
}