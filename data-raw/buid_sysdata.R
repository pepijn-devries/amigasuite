# data-raw/build_sysdata.R
# Run this script whenever data-raw/format_lib.csv or data-raw/lookup_lib.csv changes.

# --- 1. Load & Validate Format Definitions (.format_lib) ---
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
  chunk_comments         = "character",
  mutability             = "character"
)

.format_lib <- read.csv(
  file             = "data-raw/format_lib.csv",
  colClasses       = format_col_classes,
  na.strings       = character(0),
  comment.char     = "",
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
  all(nzchar(.format_lib$struct_type) | nzchar(.format_lib$var_interpreter))
)

# --- 2. Load & Validate Lookup Tables (.lookup_lib) ---
lookup_col_classes <- c(
  chunk_type   = "character",
  field_name   = "character",
  lookup_value = "character",
  bitmask      = "character",
  result       = "character",
  Comment      = "character"
)

.lookup_lib <- read.csv(
  file             = "data-raw/lookup_lib.csv",
  colClasses       = lookup_col_classes,
  na.strings       = character(0),
  comment.char     = "",
  strip.white      = FALSE,
  stringsAsFactors = FALSE,
  check.names      = FALSE
)

lkp_char_cols <- names(lookup_col_classes)
.lookup_lib[lkp_char_cols] <- lapply(.lookup_lib[lkp_char_cols], function(x) {
  x[is.na(x)] <- ""
  x
})

# Parse hex strings ("0xFFFF1000") to numeric (double) so 32-bit unsigned values never overflow
.lookup_lib$lookup_value <- as.numeric(.lookup_lib$lookup_value)
.lookup_lib$bitmask <- ifelse(
  nzchar(.lookup_lib$bitmask),
  as.numeric(.lookup_lib$bitmask),
  4294967295 # 0xFFFFFFFF default when bitmask cell is empty
)

stopifnot(
  identical(names(.lookup_lib), names(lookup_col_classes)),
  all(nzchar(.lookup_lib$chunk_type)),
  all(nzchar(.lookup_lib$field_name)),
  all(!is.na(.lookup_lib$lookup_value)),
  all(!is.na(.lookup_lib$bitmask)),
  !anyNA(.lookup_lib$result)
)

# --- 3. Load & Validate Guess Tables (.guess_lib) ---
guess_col_classes <- c(
  file_type  = "character",
  action     = "character",
  check_type = "character",
  offset     = "character",
  pattern    = "character",
  points     = "character",
  comments   = "character"
)

.guess_lib <- read.csv(
  file             = "data-raw/guess_lib.csv",
  colClasses       = guess_col_classes,
  na.strings       = character(0),
  comment.char     = "",
  strip.white      = FALSE,
  stringsAsFactors = FALSE,
  check.names      = FALSE
)

.guess_lib$offset <- as.numeric(.guess_lib$offset)
.guess_lib$points <- as.numeric(.guess_lib$points)

stopifnot(
  identical(names(.guess_lib), names(guess_col_classes)),
  all(nzchar(.guess_lib$file_type)),
  all(nzchar(.guess_lib$pattern)),
  all(nzchar(.guess_lib$action))
)

# --- 4. Save Both Internal Tables to R/sysdata.rda ---
usethis::use_data(.format_lib, .lookup_lib, .guess_lib,
                  internal = TRUE, overwrite = TRUE)
