#' Extract and Interpret a Chunk or Field by Name or Path
#'
#' @param x An `"amiga_raw"` object.
#' @param i Character path/field name or integer `node_id`.
#' @param ... Passed to `interpret()`.
#' @returns Decoded `"amiga_val"`, `data.frame`, or `list`.
#' @examples
#' mod <- read_amiga_raw(system.file("example-files", "mod.intro", package = "amigasuite"))
#' mod[["ModuleName"]]
#' @export
`[[.amiga_raw` <- function(x, i, ...) {
  interpret(x, target = i, ...)
}

#' Extract and Interpret a Chunk or Field Using `$`
#'
#' @inheritParams `[[.amiga_raw`
#' @param name Field or chunk name.
#' @returns Decoded `"amiga_val"`, `data.frame`, or `list`.
#' @examples
#' mod <- read_amiga_raw(system.file("example-files", "mod.intro", package = "amigasuite"))
#' mod$PatternOrderLength
#' @export
`$.amiga_raw` <- function(x, name) {
  interpret(x, target = name)
}

#' Top-Level Field and Chunk Names for Tab-Completion
#'
#' @inheritParams `[[.amiga_raw`
#' @returns Character vector of top-level field names under `root`.
#' @examples
#' mod <- read_amiga_raw(system.file("example-files", "mod.intro", package = "amigasuite"))
#' names(mod)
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
