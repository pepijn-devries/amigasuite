#' Construct a Tokenized or Protected AmigaBASIC File Object
#'
#' Tokenizes a character vector of AmigaBASIC source lines into a validated
#' `amiga_raw` object (`file_type = "amiga-basic"` or
#' `"amiga-basic-protected"` when `protected = TRUE`).
#'
#' @param code Character vector of AmigaBASIC source lines (e.g.
#'   `c('10 PRINT "HELLO"', '20 END')`). Lines containing embedded newlines are
#'   automatically split.
#' @param protected Logical; if `TRUE`, encrypts the tokenized payload using the
#'   AmigaBASIC `SAVE ...,P` stream cipher (`0xF4` header). Defaults to `FALSE`
#'   (`0xF5` header).
#' @return An `amiga_raw` object of type `"amiga-basic"` or
#'   `"amiga-basic-protected"`.
#' @export
new_amiga_basic <- function(code = character(0), protected = FALSE) {
  if (!is.character(code)) {
    stop("`code` must be a character vector of AmigaBASIC lines.", call. = FALSE)
  }
  lines <- unlist(strsplit(code, "\r?\n"), use.names = FALSE)
  lines <- lines[nzchar(trimws(lines))]
  
  if (length(lines) > 0L) {
    bas_obj <- new_amiga_raw(as.raw(c(0xF5L, 0x80L, 0x01L, 0x00L, 0x00L)), file_type = "amiga-basic")
    bas_obj$Lines <- lines
  } else {
    bas_obj <- new_amiga_raw(as.raw(c(0xF5L, 0x80L, 0x00L, 0x00L)), file_type = "amiga-basic")
  }
  
  if (!isTRUE(protected)) {
    return(bas_obj)
  }
  
  prot_payload <- cpp_encode_chunk(bas_obj, "amiga_basic_protected", NA_real_, NULL)
  new_amiga_raw(c(as.raw(0xF4L), prot_payload), file_type = "amiga-basic-protected")
}
