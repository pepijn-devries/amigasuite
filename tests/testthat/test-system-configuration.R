test_that("system-configuration fixture extracts scalars, structs, lookups, and sprites", {
  cfg_path <- system.file("example-files", "system-configuration", package = "amigasuite")
  skip_if_not(file.exists(cfg_path))
  
  cfg <- read_amiga_raw(cfg_path, "system-configuration")
  expect_s3_class(cfg, c("amiga_system_configuration", "amiga_raw"))
  expect_identical(length(as.raw(cfg)), 232L)
  expect_no_error(validate_amiga_raw(cfg))
  
  # Top-level lookup fields decode to human-readable labels
  expect_type(as.character(cfg$BaudRate), "character")
  expect_true(nzchar(as.character(cfg$BaudRate)))
  
  # Nested timeval structs (KeyRptSpeed / DoubleClick) decode with Seconds and Microseconds
  kr <- cfg$KeyRptSpeed
  expect_type(kr, "list")
  expect_true(all(c("Seconds", "Microseconds") %in% names(kr)))
  expect_true(is.numeric(kr$Seconds) && is.numeric(kr$Microseconds))
  
  dc <- cfg$DoubleClick
  expect_type(dc, "list")
  expect_true(all(c("Seconds", "Microseconds") %in% names(dc)))
})

test_that("Nested struct field replacement updates fixed-size buffer losslessly", {
  cfg_path <- system.file("example-files", "system-configuration", package = "amigasuite")
  skip_if_not(file.exists(cfg_path))
  
  cfg <- read_amiga_raw(cfg_path, "system-configuration")
  orig_raw <- as.raw(cfg)
  orig_micros <- cfg$KeyRptSpeed$Microseconds
  
  # Modify a nested scalar inside a struct (e.g. KeyRptSpeed$Seconds)
  cfg$KeyRptSpeed$Seconds <- 1L
  expect_no_error(validate_amiga_raw(cfg))
  expect_identical(length(as.raw(cfg)), length(orig_raw))
  expect_identical(as.integer(cfg$KeyRptSpeed$Seconds), 1L)
  expect_identical(cfg$KeyRptSpeed$Microseconds, orig_micros)
  
  # Modify an entire nested struct at once via named list
  cfg$DoubleClick <- list(Seconds = 0L, Microseconds = 500000L)
  expect_identical(as.integer(cfg$DoubleClick$Seconds), 0L)
  expect_identical(as.integer(cfg$DoubleClick$Microseconds), 500000L)
  
  # Disk write + re-read round-trip preserves exact bytes
  tmp <- tempfile()
  on.exit(unlink(tmp), add = TRUE)
  write_amiga_raw(cfg, tmp)
  reloaded <- read_amiga_raw(tmp, "system-configuration")
  expect_identical(as.raw(reloaded), as.raw(cfg))
  expect_identical(as.integer(reloaded$KeyRptSpeed$Seconds), 1L)
  expect_identical(as.integer(reloaded$DoubleClick$Microseconds), 500000L)
})

test_that("Lookup fields support case-insensitive labels and numeric pass-through", {
  cfg_path <- system.file("example-files", "system-configuration", package = "amigasuite")
  skip_if_not(file.exists(cfg_path))
  
  cfg <- read_amiga_raw(cfg_path, "system-configuration")
  
  # Exact uppercase label
  cfg$BaudRate <- "BAUD_110"
  expect_identical(as.character(cfg$BaudRate), "BAUD_110")
  
  # Case-insensitive + whitespace-trimmed label
  cfg$BaudRate <- "  baud_9600 "
  expect_identical(as.character(cfg$BaudRate), "BAUD_9600")
  
  # Unknown lookup label throws informative error
  expect_error(cfg$BaudRate <- "BAUD_NOT_A_RATE", "Unknown label")
})

test_that("system-configuration enforces integer bounds and unknown field errors", {
  cfg_path <- system.file("example-files", "system-configuration", package = "amigasuite")
  skip_if_not(file.exists(cfg_path))
  
  cfg <- read_amiga_raw(cfg_path, "system-configuration")
  
  # Non-existent field on root or nested struct
  expect_error(cfg$NonExistentField <- 1L, "not found")
  
  # Out-of-bounds integer assignment rejects invalid values
  expect_error(cfg$KeyRptSpeed$Seconds <- -1L)
  expect_error(cfg$KeyRptSpeed$Seconds <- NA_integer_)
})

test_that("system-configuration edits string_null and palette0 fields cleanly", {
  fl <- system.file("example-files", "system-configuration", package = "amigasuite")
  sc <- read_amiga_raw(fl, "system-configuration")
  
  sc$PrinterFilename <- "foobar"
  expect_identical(as.character(sc$PrinterFilename), "foobar")
  
  # Reject string that leaves no room for null terminator in fixed 30-byte field
  expect_error(sc$PrinterFilename <- strrep("x", 30L), "null-terminated")
  
  pal <- sc$WBColors
  pal[1L] <- "#112233"
  sc$WBColors <- pal
  expect_identical(as.character(sc$WBColors)[1L], "#112233")
})

test_that("new_system_configuration builds a valid 232-byte default Preferences object", {
  cfg <- new_system_configuration()
  
  expect_s3_class(cfg, c("amiga_system_configuration", "amiga_raw"))
  expect_identical(attr(cfg, "file_type"), "system-configuration")
  expect_identical(length(as.raw(cfg)), 232L)
  expect_no_error(validate_amiga_raw(cfg))
})

test_that("new_system_configuration applies named overrides and rejects unnamed arguments", {
  cfg <- new_system_configuration(
    BaudRate = "BAUD_19200",
    LaceWB = "LACE",
    FontHeight = 9L
  )
  
  expect_identical(as.character(cfg$BaudRate), "BAUD_19200")
  expect_identical(as.character(cfg$LaceWB), "LACE")
  expect_identical(as.integer(cfg$FontHeight), 9L)
  expect_identical(length(as.raw(cfg)), 232L)
  
  expect_error(new_system_configuration("BAUD_19200"), "must be named")
})
