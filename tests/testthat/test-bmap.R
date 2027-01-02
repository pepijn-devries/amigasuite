test_that("dos-subset.bmap is auto-detected and decoded accurately", {
  bmap_path <- system.file("example-files", "dos-subset.bmap", package = "amigasuite")
  skip_if_not(file.exists(bmap_path), "dos-subset.bmap example file not found")
  
  bmap <- read_amiga_raw(bmap_path)
  
  expect_s3_class(bmap, "amiga_raw")
  expect_identical(attr(bmap, "file_type"), "amiga-basic-bmap")
  expect_equal(length(bmap$Entries), 2L)
  
  # First entry: xOpen(name = D1, accessMode = D2), LVO = -30
  entry1 <- bmap$Entries[[1]]
  expect_equal(as.character(entry1$FunctionName), "xOpen")
  expect_equal(as.integer(entry1$LibraryVectorOffset), -30L)
  expect_equal(as.character(entry1$Registers), c("D1", "D2"))
  
  # Second entry: xClose(file = D1), LVO = -36
  entry2 <- bmap$Entries[[2]]
  expect_equal(as.character(entry2$FunctionName), "xClose")
  expect_equal(as.integer(entry2$LibraryVectorOffset), -36L)
  expect_equal(as.character(entry2$Registers), "D1")
})

test_that("bmap round-trip encoding preserves exact binary layout", {
  bmap_path <- system.file("example-files", "dos-subset.bmap", package = "amigasuite")
  skip_if_not(file.exists(bmap_path), "dos-subset.bmap example file not found")
  
  raw_orig <- readBin(bmap_path, "raw", n = file.size(bmap_path))
  bmap <- read_amiga_raw(bmap_path)
  
  # Modify fields in place and restore original values to trigger re-encoding
  bmap$Entries[[1]]$FunctionName <- "xOpen"
  bmap$Entries[[1]]$LibraryVectorOffset <- -30L
  bmap$Entries[[1]]$Registers <- c("D1", "D2")
  
  tmp_out <- tempfile(fileext = ".bmap")
  on.exit(unlink(tmp_out), add = TRUE)
  write_amiga_raw(bmap, tmp_out)
  
  raw_written <- readBin(tmp_out, "raw", n = file.size(tmp_out))
  expect_identical(raw_written, raw_orig)
})

test_that("bmap handles zero-argument routines (empty Registers) and in-place edits", {
  # Synthetic BMAP containing xInput (LVO -54, 0 registers -> 0x00 terminator only)
  # followed by Seek (LVO -66, registers D1, D2, D3)
  raw_synthetic <- c(
    charToRaw("xInput"), as.raw(c(0x00, 0xFF, 0xCA, 0x00)),
    charToRaw("Seek"),   as.raw(c(0x00, 0xFF, 0xBE, 0x02, 0x03, 0x04, 0x00))
  )
  
  tmp_in <- tempfile(fileext = ".bmap")
  tmp_out <- tempfile(fileext = ".bmap")
  on.exit(unlink(c(tmp_in, tmp_out)), add = TRUE)
  writeBin(raw_synthetic, tmp_in)
  
  bmap <- read_amiga_raw(tmp_in)
  expect_identical(attr(bmap, "file_type"), "amiga-basic-bmap")
  expect_equal(length(bmap$Entries), 2L)
  
  # Zero-argument entry decodes to empty register vector without UNKNOWN(0)
  expect_equal(as.character(bmap$Entries[[1]]$FunctionName), "xInput")
  expect_equal(as.integer(bmap$Entries[[1]]$LibraryVectorOffset), -54L)
  expect_length(bmap$Entries[[1]]$Registers, 0L)
  
  # Multi-argument entry decodes registers in parameter order
  expect_equal(as.character(bmap$Entries[[2]]$FunctionName), "Seek")
  expect_equal(as.integer(bmap$Entries[[2]]$LibraryVectorOffset), -66L)
  expect_equal(as.character(bmap$Entries[[2]]$Registers), c("D1", "D2", "D3"))
  
  # In-place edit: change Seek registers to A0, D0 and verify binary shift
  bmap$Entries[[2]]$Registers <- c("A0", "D0")
  write_amiga_raw(bmap, tmp_out)
  
  bmap_reloaded <- read_amiga_raw(tmp_out)
  expect_equal(as.character(bmap_reloaded$Entries[[2]]$Registers), c("A0", "D0"))
  expect_equal(as.integer(bmap_reloaded$Entries[[2]]$LibraryVectorOffset), -66L)
})

test_that("guess_file_type rejects invalid or non-bmap files", {
  # Missing trailing 0x00 terminator
  bad_tail <- c(charToRaw("xOpen"), as.raw(c(0x00, 0xFF, 0xE2, 0x02, 0x03)))
  expect_identical(amigasuite:::guess_file_type(bad_tail, "test.bmap"), "unknown")
  
  # Too short (< 5 bytes)
  too_short <- as.raw(c(0x41, 0x00, 0xFF, 0x00))
  expect_identical(amigasuite:::guess_file_type(too_short, "tiny.bmap"), "unknown")
})
