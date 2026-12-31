# R/extract.R

#' Extract and interpret a chunk or field by name or path
#'
#' @param x An `"amiga_raw"` object.
#' @param i Character path/field name or integer `node_id`.
#' @param ... Passed to `interpret()`.
#' @returns Decoded `"amiga_val"`, `data.frame`, or `list`.
#' @export
`[[.amiga_raw` <- function(x, i, ...) {
  interpret(x, target = i, ...)
}

#' Extract and interpret a chunk or field using `$`
#'
#' @param x An `"amiga_raw"` object.
#' @param name Field or chunk name.
#' @returns Decoded `"amiga_val"`, `data.frame`, or `list`.
#' @export
`$.amiga_raw` <- function(x, name) {
  interpret(x, target = name)
}

#' Top-level field and chunk names for tab-completion
#'
#' @param x An `"amiga_raw"` object.
#' @returns Character vector of top-level field names under `root`.
#' @export
names.amiga_raw <- function(x) {
  cmap <- attr(x, "chunk_map", exact = TRUE)
  if (!is.data.frame(cmap)) return(character(0))
  unique(cmap$field_name[!is.na(cmap$parent_id) & cmap$parent_id == 1L])
}

#' @importFrom utils .DollarNames
#' @export
.DollarNames.amiga_raw <- function(x, pattern = "") {
  grep(pattern, names(x), value = TRUE)
}
