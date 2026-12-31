#' Construct a Tokenised or Protected AmigaBASIC File Object
#'
#' Tokenises a character vector of AmigaBASIC source lines into a validated
#' `amiga_raw` object (`file_type = "amiga-basic"` or
#' `"amiga-basic-protected"` when `protected = TRUE`).
#'
#' @param code Character vector of AmigaBASIC source lines (e.g.
#'   `c('10 PRINT "HELLO"', '20 END')`). Lines containing embedded newlines are
#'   automatically split. Lines containing only blanks/whitespaces are stripped.
#' @param protected Logical; if `TRUE`, encrypts the tokenised payload using the
#'   AmigaBASIC `SAVE ...,P` stream cipher (`0xF4` header). Defaults to `FALSE`
#'   (`0xF5` header).
#' @returns An `amiga_raw` object of type `"amiga-basic"` or
#'   `"amiga-basic-protected"`.
#' @seealso [new_amiga_raw()], [read_amiga_raw()], [write_amiga_raw()]
#' @examples
#' bas <- new_amiga_basic(c('10 PRINT "HELLO"', '20 END'))
#' bas$Lines$Tokens
#'
#' prot <- new_amiga_basic(c('10 x = 42 : PRINT x', '20 END'), protected = TRUE)
#' prot$ProtectedData$Lines$Tokens
#' @export
new_amiga_basic <- function(code = character(0), protected = FALSE) {
  if (!is.character(code)) {
    stop("`code` must be a character vector of AmigaBASIC lines.", call. = FALSE)
  }
  lines <- unlist(strsplit(code, "\r?\n"), use.names = FALSE)
  lines <- lines[nzchar(trimws(lines))]
  
  if (length(lines) > 0L) {
    lut <- .lookup_lib[trimws(.lookup_lib$chunk_type) == "amiga_basic_body", , drop = FALSE]
    enc <- cpp_encode_chunk(lines, "amiga_basic_tokens", NA_real_, list(lookup = lut, fields = list()))
    recs <- lapply(enc$value, function(tok) {
      c(as.raw(length(tok) + 1L), tok)
    })
    recs_raw <- unlist(recs, use.names = FALSE)
    pad_raw <- if (length(recs_raw) %% 2L == 1L) as.raw(0x00L) else raw(0L)
    sym <- if (length(enc$SymbolTable) > 0L) enc$SymbolTable else raw(0L)
    plain_raw <- c(as.raw(c(0xF5L, 0x00L)), recs_raw, pad_raw, as.raw(c(0x00L, 0x00L)), sym)
  } else {
    plain_raw <- as.raw(c(0xF5L, 0x00L, 0x00L, 0x00L))
  }
  
  bas_obj <- new_amiga_raw(plain_raw, file_type = "amiga-basic")
  if (!isTRUE(protected)) {
    return(bas_obj)
  }
  
  prot_payload <- cpp_encode_chunk(bas_obj, "amiga_basic_protected", NA_real_, NULL)
  new_amiga_raw(c(as.raw(0xF4L), prot_payload), file_type = "amiga-basic-protected")
}
