format_col_classes <- c(
  file_type              = "character",
  chunk_type             = "character",
  field_name             = "character",
  byte_length            = "character",
  repeat_count           = "character",
  pad_align              = "integer",
  condition              = "character",
  seek_offset            = "character",
  struct_type            = "character",
  var_interpreter        = "character",
  interpret_dependencies = "character",
  size_field             = "character",
  chunk_description      = "character",
  chunk_comments         = "character"
)

.format_lib <- read.csv(
  file             = "data-raw/format_lib.csv",
  colClasses       = format_col_classes,
  na.strings       = character(0), # keep empty cells as "" instead of NA
  strip.white      = FALSE,
  stringsAsFactors = FALSE,
  check.names      = FALSE
)

char_cols <- names(format_col_classes)[format_col_classes == "character"]
.format_lib[char_cols] <- lapply(.format_lib[char_cols], function(x) {
  x[is.na(x)] <- ""
  x
})
.format_lib$pad_align[is.na(.format_lib$pad_align)] <- 1L

stopifnot(
  identical(names(.format_lib), names(format_col_classes)),
  all(nzchar(.format_lib$file_type)),
  all(nzchar(.format_lib$chunk_type)),
  all(nzchar(.format_lib$field_name)),
  all(!is.na(.format_lib$pad_align) & .format_lib$pad_align >= 1L),
  # Every row must either point to a sub-struct or specify a var_interpreter
  all(nzchar(.format_lib$struct_type) | nzchar(.format_lib$var_interpreter))
)

# 5. Optional: load companion lookup table CSV if present
if (file.exists("data-raw/lookup_tables.csv")) {
  lookup_col_classes <- c(
    table_name  = "character",
    mode        = "character",
    raw_value   = "integer",
    label       = "character",
    description = "character"
  )
  .lookup_lib <- read.csv(
    file             = "data-raw/lookup_tables.csv",
    colClasses       = lookup_col_classes,
    na.strings       = character(0),
    strip.white      = FALSE,
    stringsAsFactors = FALSE
  )
  usethis::use_data(.format_lib, .lookup_lib, internal = TRUE, overwrite = TRUE)
} else {
  usethis::use_data(.format_lib, internal = TRUE, overwrite = TRUE)
}
