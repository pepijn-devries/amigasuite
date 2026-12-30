test_that("AmigaBASIC fixture extracts lines, symbols, and metadata cleanly", {
  bas_path <- system.file("example-files", "demo.bas", package = "amigasuite")
  skip_if_not(file.exists(bas_path))
  
  bas <- read_amiga_raw(bas_path, "amiga-basic")
  expect_s3_class(bas, c("amiga_amiga_basic", "amiga_raw"))
  expect_identical(as.raw(bas$Magic), as.raw(c(0xf5, 0x00)))
  expect_identical(as.integer(bas$Terminator), 0L)
  
  # SymbolTable decodes to actual variable names ("t" and "i")
  syms <- as.character(bas$SymbolTable)
  expect_identical(syms, c("t", "i"))
  
  # Lines decode as a uniform data.frame with resolved variable names
  lines <- bas$Lines
  expect_s3_class(lines, "data.frame")
  expect_identical(nrow(lines), 46L)
  expect_identical(lines$Tokens[1L], 'OPEN "ball.shp" FOR INPUT AS 1')
  expect_identical(lines$Tokens[8L], "LET t=0")
  expect_identical(lines$Tokens[25L], "FOR i% = 0 TO 7")
  expect_identical(lines$Tokens[39L], 'PRINT "Press any key to stop..."')
})

test_that("Single-line replacement updates LineLength, alignment, and round-trips", {
  bas_path <- system.file("example-files", "demo.bas", package = "amigasuite")
  skip_if_not(file.exists(bas_path))
  
  bas <- read_amiga_raw(bas_path, "amiga-basic")
  orig_len <- bas$Lines$LineLength[39L]
  
  bas$Lines$Tokens[39L] <- 'PRINT "foobar"'
  expect_no_error(validate_amiga_raw(bas))
  expect_identical(nrow(bas$Lines), 46L)
  expect_identical(bas$Lines$Tokens[39L], 'PRINT "foobar"')
  expect_lt(bas$Lines$LineLength[39L], orig_len)
  
  # Untouched lines and symbols remain intact
  expect_identical(bas$Lines$Tokens[1L], 'OPEN "ball.shp" FOR INPUT AS 1')
  expect_identical(bas$Lines$Tokens[46L], "END")
  expect_identical(as.character(bas$SymbolTable), c("t", "i"))
  
  # Disk write + re-read round-trip
  tmp <- tempfile(fileext = ".bas")
  on.exit(unlink(tmp), add = TRUE)
  write_amiga_raw(bas, tmp)
  reloaded <- read_amiga_raw(tmp, "amiga-basic")
  expect_identical(reloaded$Lines$Tokens[39L], 'PRINT "foobar"')
  expect_identical(as.character(reloaded$SymbolTable), c("t", "i"))
})

test_that("SymbolTable interns new variables and prunes removed ones", {
  bas_path <- system.file("example-files", "demo.bas", package = "amigasuite")
  skip_if_not(file.exists(bas_path))
  
  bas <- read_amiga_raw(bas_path, "amiga-basic")
  
  # 1. Introducing a new variable appends it to SymbolTable
  bas$Lines$Tokens[8L] <- "LET speed = 0"
  expect_true("speed" %in% as.character(bas$SymbolTable))
  expect_true("t" %in% as.character(bas$SymbolTable)) # still referenced on lines 11-13, 41-43
  
  # 2. Replacing all references to "t" with "angle" prunes "t" and remaps indices
  lines <- bas$Lines
  lines$Tokens <- gsub("\\bt\\b", "angle", lines$Tokens)
  bas$Lines <- lines
  
  syms <- as.character(bas$SymbolTable)
  expect_false("t" %in% syms)
  expect_true("angle" %in% syms)
  expect_true("i" %in% syms)
  expect_identical(bas$Lines$Tokens[13L], "  angle=angle+0.001")
  expect_identical(bas$Lines$Tokens[25L], "FOR i% = 0 TO 7")
})

test_that("AmigaBASIC tokenizer handles syntax quirks and edge cases", {
  bas_path <- system.file("example-files", "demo.bas", package = "amigasuite")
  skip_if_not(file.exists(bas_path))
  
  bas <- read_amiga_raw(bas_path, "amiga-basic")
  lines <- bas$Lines
  
  # Leading indentation, '?' shorthand, and inline comments (' / REM)
  lines$Tokens[1L] <- "  ? \"indented\" ' comment with PRINT inside"
  # String built-in keywords ending in '$' must not become symbols
  lines$Tokens[2L] <- "a$ = CHR$(65) + LEFT$(INKEY$, 1)"
  # Numeric line label + GOTO line reference + hex/octal constants
  lines$Tokens[3L] <- "100 x% = &HFF + &O10 : GOTO 100"
  # Label definition + label reference + DEF FN
  lines$Tokens[4L] <- "my.label: DEF FNcalc(z) = z * 2 : GOSUB my.label"
  # Empty line
  lines$Tokens[5L] <- ""
  
  bas$Lines <- lines
  expect_no_error(validate_amiga_raw(bas))
  
  decoded <- bas$Lines$Tokens
  expect_identical(decoded[1L], "  PRINT \"indented\" ' comment with PRINT inside")
  expect_identical(decoded[2L], "a$ = CHR$(65) + LEFT$(INKEY$, 1)")
  expect_match(decoded[3L], "^100 x% = &HFF \\+ &O10 : GOTO 100$")
  expect_match(decoded[4L], "my\\.label: DEF FNcalc\\(z\\) = z \\* 2 : GOSUB my\\.label")
  expect_identical(decoded[5L], "")
  
  # Built-in $-keywords should not pollute SymbolTable
  syms <- as.character(bas$SymbolTable)
  expect_false(any(c("CHR$", "LEFT$", "INKEY$") %in% toupper(syms)))
  expect_true(all(c("a", "x", "my.label", "calc", "z") %in% syms))
})

test_that("Immutable and derived AmigaBASIC fields reject direct assignment", {
  bas_path <- system.file("example-files", "demo.bas", package = "amigasuite")
  skip_if_not(file.exists(bas_path))
  
  bas <- read_amiga_raw(bas_path, "amiga-basic")
  
  expect_error(bas$Magic <- as.raw(c(0xf4, 0xc2)), "immutable")
  expect_error(bas$Terminator <- 1L, "derived")
  expect_error(bas$SymbolTable <- c("a", "b"), "derived")
  expect_error(
    {
      lines <- bas$Lines
      lines$LineLength[1L] <- 99L
      bas$Lines <- lines
    },
    "derived"
  )
  expect_error(
    {
      prot <- new_amiga_basic(protected = TRUE)
      prot$Magic <- as.raw(0xf5)
    }, "immutable")
})

test_that("amiga-basic decodes SymbolTable with leading AmigaBASIC 1.2+ header byte (> 40)", {
  bas_path <- system.file("example-files", "demo.bas", package = "amigasuite")
  skip_if_not(file.exists(bas_path))
  
  bas <- read_amiga_raw(bas_path, "amiga-basic")
  
  # Prepend a 1-byte header (> 40, e.g. 0x74) to SymbolTable to simulate AmigaBASIC 1.2+ saves
  raw_bytes <- as.raw(bas)
  st_off <- subset(chunk_map(bas), field_name == "SymbolTable")$offset
  patched <- c(
    raw_bytes[seq_len(st_off)],
    as.raw(0x74),
    raw_bytes[seq.int(st_off + 1L, length(raw_bytes))]
  )
  
  bas_12 <- amigasuite:::new_amiga_raw(patched, file_type = "amiga-basic")
  expect_identical(bas_12$Lines$Tokens, bas$Lines$Tokens)
})

test_that("new_amiga_basic constructs empty, single-line, and multi-line programs", {
  expect_error(new_amiga_basic(123), "character")
  blank <- new_amiga_basic()
  expect_identical(as.integer(blank$Terminator), 0L)
  one_ln <- new_amiga_basic('PRINT "hi"')
  expect_identical(as.character(one_ln$Lines$Tokens), 'PRINT "hi"')
  multi <- new_amiga_basic("10 a = 1\n20 PRINT \"hello world\"")
  expect_identical(as.character(multi$Lines$Tokens), c("10 a = 1", '20 PRINT "hello world"'))
  expect_identical(as.character(multi$SymbolTable), "a")
})

test_that("protected 0xF4 programs decrypt, edit in-place, and round-trip", {
  enc <- new_amiga_basic(c('10 n = 5 : PRINT n', '20 END'), protected = TRUE)
  expect_identical(as.raw(enc)[1L], as.raw(0xf4))
  dec <- enc$ProtectedData
  dec$Lines$Tokens[1L] <- '10 n = 9 : PRINT n'
  enc$ProtectedData <- dec
  expect_identical(enc$ProtectedData$Lines$Tokens[1L], '10 n = 9 : PRINT n')
  tmp_p <- tempfile(fileext = ".bas")
  on.exit(unlink(tmp_p), add = TRUE)
  write_amiga_raw(enc, tmp_p)
  expect_identical(attr(read_amiga_raw(tmp_p), "file_type"), "amiga-basic-protected")
})
