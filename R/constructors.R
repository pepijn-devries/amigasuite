# R/constructors.R

#' Low-level constructor for amiga_raw objects
#'
#' @param x A `raw` vector containing the untouched file bytes.
#' @param chunk_map A `data.frame` of byte offsets and lengths produced by `cpp_map_file()`.
#' @param file_type Character scalar identifying the format (e.g. `"iff"`, `"tracker-module"`).
#' TODO default `"guess"`
#' @param source_path Optional character scalar recording the origin file path. It
#' can also be a [adfExplorer::virtual_path()] referencing a virtual file.
#' @returns An S3 object of class `c("amiga_<type>", "amiga_raw")`.
#' @keywords internal
new_amiga_raw <- function(
    x, chunk_map, file_type = "guess", source_path = NA_character_) {
  stopifnot(
    is.raw(x),
    missing(chunk_map) || is.data.frame(chunk_map),
    is.character(file_type),
    length(file_type) == 1L
  )
  
  if (identical(file_type, "guess")) {
    file_type <- guess_file_type(x, source_path = source_path)
  }
  
  source_path <- source_path_string(source_path)

  if (missing(chunk_map)) {
    
    map_raw_data(x, file_type, source_path)
    
  } else {
    classes <- build_amiga_classes(x, chunk_map, file_type)
    
    structure(
      x,
      chunk_map   = chunk_map,
      file_type   = file_type,
      source_path = source_path[1L],
      class       = classes
    )
  }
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
#' @returns Returns `x` invisibly if valid; otherwise throws an informative error.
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
#' @param path Path to the binary file. It can also be a
#'   [adfExplorer::virtual_path()] referencing a virtual file.
#' @param file_type Format identifier matching `.format_lib` (e.g., `"iff"`,
#'   `"tracker-module"`, `"system-configuration"`, `"font-contents"`, `"diskfont"`).
#'   TODO default `"guess"`
#' @returns A validated S3 object inheriting from `"amiga_raw"`.
#' @export
read_amiga_raw <- function(path, file_type = "guess") {
  raw_data <- 
    if (inherits(path, c("virtual_path", "adf_file_con"))) {
      read_adf_bytes(path)
    } else {
      if (!file.exists(path)) {
        stop("File does not exist: ", path, call. = FALSE)
      }
      file_size <- file.info(path)$size
      path <- normalizePath(path, mustWork = FALSE)
      readBin(path, what = "raw", n = file_size)
    }
  new_amiga_raw(raw_data, file_type = file_type, source_path = path)
}

#' Write an amiga_raw object back to disk losslessly
#'
#' @param x An `"amiga_raw"` object.
#' @param path Destination file path. It can also be a
#'   [adfExplorer::virtual_path()] referencing a virtual file.
#' @returns Returns `path` invisibly.
#' @export
write_amiga_raw <- function(x, path) {
  validate_amiga_raw(x)
  if (inherits(path, c("virtual_path", "adf_file_con"))) {
    if (!requireNamespace("adfExplorer", quietly = TRUE)) {
      stop("Writing to a virtual path requires package 'adfExplorer'.", call. = FALSE)
    }
    con <- if (inherits(path, "adf_file_con")) path else adfExplorer::adf_file_con(path, writable = TRUE)
    if (!inherits(path, "adf_file_con")) on.exit(close(con), add = TRUE)
    adfExplorer::writeBin(as.raw(x), con = con)
  } else {
    writeBin(as.raw(x), con = path)
  }
  invisible(path)
}

#' Extract the structural chunk map of an amiga_raw object
#'
#' @param x An `"amiga_raw"` object.
#' @returns A `data.frame` mapping byte offsets and lengths.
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

read_adf_bytes <- function(target, writable = FALSE) {
  if (!requireNamespace("adfExplorer", quietly = TRUE))
    stop("Package 'adfExplorer' is required for virtual ADF paths.", call. = FALSE)
  con <- if (inherits(target, "adf_file_con")) {
    target
  } else {
    adfExplorer::adf_file_con(target, writable = writable)
  }
  if (!inherits(target, "adf_file_con")) on.exit(close(con), add = TRUE)
  if (writable) return(con)
  chunks <- list()
  while (length(buf <- adfExplorer::readBin(con, "raw", n = 65536L)) > 0L)
    chunks[[length(chunks) + 1L]] <- buf
  unlist(chunks, use.names = FALSE)
}

source_path_string <- function(src) {
  if (is.null(src) || inherits(src, "connection") || is.environment(src) || typeof(src) == "externalptr") {
    return(NA_character_)
  }
  if (inherits(src, "virtual_path")) {
    return(format(src)[1L])
  }
  as.character(src)[1L]
}
