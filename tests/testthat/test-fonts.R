test_that("font-contents reads AmigaFFH.font header and Entries", {
  fc_path <- testthat::test_path("fixtures", "AmigaFFH.font")
  skip_if_not(file.exists(fc_path), "AmigaFFH.font fixture not available")
  
  fc <- read_amiga_raw(fc_path, "font-contents")
  expect_s3_class(fc, "amiga_raw")
  expect_identical(attr(fc, "file_type"), "font-contents")
  expect_identical(as.integer(fc$fch_NumEntries), 2L)
  
  entries <- fc$Entries
  expect_length(entries, 2L)
  heights <- vapply(entries, function(e) as.integer(e$fc_YSize), integer(1L))
  expect_setequal(heights, c(8L, 9L))
  paths <- vapply(entries, function(e) as.character(e$fc_FileName), character(1L))
  expect_true(all(grepl("AmigaFFH/(8|9)$", paths)))
})

test_that("diskfont reads AmigaFFH/8 and AmigaFFH/9 metadata and CharData strike", {
  font_paths <- testthat::test_path("fixtures", "AmigaFFH", c("8", "9"))
  skip_if_not(all(file.exists(font_paths)), "AmigaFFH diskfont fixtures not available")
  
  expected_heights <- c(8L, 9L)
  for (i in seq_along(font_paths)) {
    fnt <- read_amiga_raw(font_paths[i], "diskfont")
    expect_s3_class(fnt, "amiga_raw")
    expect_identical(attr(fnt, "file_type"), "diskfont")
    expect_identical(as.integer(fnt$HunkHeader), 1011L) # 0x000003F3
    expect_identical(as.integer(fnt$dfh_FileID), 3968L) # 0x0F80
    expect_identical(as.integer(fnt$tf_YSize), expected_heights[i])
    
    strike <- fnt$CharData
    expect_s3_class(strike, "amiga_bitmap")
    expect_identical(nrow(strike), expected_heights[i])
    expect_identical(ncol(strike), as.integer(fnt$tf_Modulo) * 8L)
    expect_identical(as.integer(attr(strike, "depth")), 1L)
    
    n_glyphs <- as.integer(fnt$tf_HiChar) - as.integer(fnt$tf_LoChar) + 2L
    expect_length(fnt$CharLoc, n_glyphs * 2L)
  }
})

test_that("slice_amiga_bitmap extracts glyphs and validates bounds", {
  f9_path <- testthat::test_path("fixtures", "AmigaFFH", "9")
  skip_if_not(file.exists(f9_path), "AmigaFFH/9 fixture not available")
  
  fnt <- read_amiga_raw(f9_path, "diskfont")
  strike <- fnt$CharData
  loc <- matrix(as.integer(fnt$CharLoc), nrow = 2L)
  
  slices <- slice_amiga_bitmap(
    strike,
    x_offset = loc[1L, 1:5],
    width = loc[2L, 1:5],
    names = paste0("g", 1:5)
  )
  expect_type(slices, "list")
  expect_length(slices, 5L)
  expect_identical(names(slices), paste0("g", 1:5))
  expect_true(all(vapply(slices, inherits, logical(1L), "amiga_bitmap")))
  expect_identical(vapply(slices, nrow, integer(1L), USE.NAMES = FALSE), rep(as.integer(fnt$tf_YSize), 5L))
  expect_identical(vapply(slices, ncol, integer(1L), USE.NAMES = FALSE), loc[2L, 1:5])
  
  # Zero-width slice produces height x 0 amiga_bitmap cleanly
  zero_slice <- slice_amiga_bitmap(strike, x_offset = 0L, width = 0L)[[1L]]
  expect_s3_class(zero_slice, "amiga_bitmap")
  expect_identical(dim(zero_slice), c(as.integer(fnt$tf_YSize), 0L))
  
  # Out-of-bounds errors
  expect_error(slice_amiga_bitmap("not_a_bitmap", 0L, 4L), "amiga_bitmap")
  expect_error(slice_amiga_bitmap(strike, x_offset = ncol(strike), width = 4L), "Horizontal")
  expect_error(slice_amiga_bitmap(strike, x_offset = 0L, width = 4L, y_offset = nrow(strike), height = 2L), "Vertical")
})

test_that("amiga_glyphs supports indexing, replacement, printing, and round-trip font updates", {
  f9_path <- testthat::test_path("fixtures", "AmigaFFH", "9")
  skip_if_not(file.exists(f9_path), "AmigaFFH/9 fixture not available")
  
  fnt <- read_amiga_raw(f9_path, "diskfont")
  glyphs <- amiga_glyphs(fnt)
  expect_s3_class(glyphs, "amiga_glyphs")
  expect_output(print(glyphs), "<amiga_glyphs:")
  
  # Subsetting with [[, $, and [
  g_a <- glyphs[["A"]]
  expect_s3_class(g_a, "amiga_bitmap")
  expect_identical(glyphs$A, g_a)
  
  sub_g <- glyphs[c("A", "B", "C")]
  expect_s3_class(sub_g, "amiga_glyphs")
  expect_length(sub_g, 3L)
  expect_identical(names(sub_g), c("A", "B", "C"))
  
  # Edit glyph pixels via [[<- and $<- and commit back to diskfont
  g_a_mod <- g_a
  g_a_mod[, 1L] <- as.integer(1L - g_a_mod[, 1L])
  glyphs[["A"]] <- g_a_mod
  expect_identical(as.matrix(glyphs[["A"]]), as.matrix(g_a_mod))
  
  g_b_mod <- glyphs$B
  g_b_mod[1L, ] <- as.integer(1L - g_b_mod[1L, ])
  glyphs$B <- g_b_mod
  expect_identical(as.matrix(glyphs$B), as.matrix(g_b_mod))
  
  amiga_glyphs(fnt) <- glyphs
  
  # Verify round-trip persistence after re-extracting glyphs
  glyphs_after <- amiga_glyphs(fnt)
  expect_identical(as.matrix(glyphs_after[["A"]]), as.matrix(g_a_mod))
  expect_identical(as.matrix(glyphs_after[["B"]]), as.matrix(g_b_mod))
  
  # Validation checks on invalid glyph replacements
  expect_error(glyphs[["A"]] <- "invalid", "amiga_bitmap")
  short_g <- slice_amiga_bitmap(g_a, x_offset = 0L, width = ncol(g_a), height = nrow(g_a) - 1L)[[1L]]
  expect_error(glyphs[["A"]] <- short_g, "height")
  
})

test_that("amiga_glyphs list constructor, [<- replacement, and strike resizing work", {
  f9_path <- testthat::test_path("fixtures", "AmigaFFH", "9")
  skip_if_not(file.exists(f9_path), "AmigaFFH/9 fixture not available")
  
  fnt <- read_amiga_raw(f9_path, "diskfont")
  glyphs <- amiga_glyphs(fnt)
  
  # 1. List constructor (unnamed auto-naming + validation errors)
  gl_list <- amiga_glyphs(list(glyphs[["A"]], glyphs[["B"]], glyphs[[".notdef"]]), lo_char = 65L)
  expect_s3_class(gl_list, "amiga_glyphs")
  expect_identical(names(gl_list), c("A", "B", ".notdef"))
  
  mod <- read_amiga_raw(system.file("example-files", "mod.intro", package = "amigasuite"), "tracker-module")
  expect_error(amiga_glyphs(mod), "diskfont")
  expect_error(amiga_glyphs(list()), "non-empty list")
  expect_error(amiga_glyphs(list(glyphs[["A"]], slice_amiga_bitmap(glyphs[["B"]], 0L, 4L, height = 4L)[[1L]])), "identical height")
  
  # 2. Vector sub-assignment ([<-) with single bitmap, list, and invalid input
  g_a <- glyphs[["A"]]
  g_b <- glyphs[["B"]]
  glyphs["A"] <- g_a
  glyphs[c("A", "B")] <- list(g_a, g_b)
  expect_error(glyphs["A"] <- "invalid", "amiga_bitmap")
  
  # 3. Reject depth > 1 amiga_bitmap (e.g., multi-plane icon bitmap)
  ic <- read_amiga_raw(system.file("example-files", "icons", "disk.info", package = "amigasuite"), "workbench-icon")
  if (as.integer(attr(ic$FirstImageData, "depth")) > 1L) {
    hi_depth <- slice_amiga_bitmap(ic$FirstImageData, 0L, 4L, height = nrow(g_a))[[1L]]
    expect_error(glyphs[["A"]] <- hi_depth, "bit depth 1")
  }
  
  # 4. Validation errors in amiga_glyphs<-
  expect_error(amiga_glyphs(mod) <- glyphs, "diskfont")
  expect_error(amiga_glyphs(fnt) <- list(g_a), "amiga_glyphs")
  expect_error(amiga_glyphs(fnt) <- gl_list, "Expected")
  
  # 5. Strike-width resizing when glyphs widen past old tf_Modulo
  wide_g <- slice_amiga_bitmap(fnt$CharData, x_offset = 0L, width = ncol(fnt$CharData))[[1L]]
  for (nm in utils::head(names(glyphs), 5L)) {
    w_copy <- wide_g
    w_copy[1L, seq_len(min(5L, ncol(w_copy)))] <- as.integer(1L - w_copy[1L, seq_len(min(5L, ncol(w_copy)))])
    glyphs[[nm]] <- w_copy
  }
  old_mod <- as.integer(fnt$tf_Modulo)
  amiga_glyphs(fnt) <- glyphs
  expect_gt(as.integer(fnt$tf_Modulo), old_mod)
  expect_identical(as.matrix(amiga_glyphs(fnt)[["A"]]), as.matrix(glyphs[["A"]]))
})

test_that("new_diskfont builds blank, proportional, and pre-populated fonts", {
  fnt <- new_diskfont(name = "demo", x_size = 8L, y_size = 8L, lo_char = 65L, hi_char = 67L)
  expect_identical(attr(fnt, "file_type"), "diskfont")
  expect_identical(as.integer(fnt$tf_Modulo), 2L)
  expect_length(amiga_glyphs(fnt), 4L)
  
  prop <- new_diskfont(name = "prop", x_size = 6L, y_size = 8L, proportional = TRUE)
  expect_true(all(c("CharSpace", "CharKern") %in% chunk_map(prop)$field_name))
  
  m_a <- matrix(c(0, 1, 1, 0, 1, 0, 0, 1), nrow = 4L, ncol = 2L)
  fnt_g <- new_diskfont(x_size = 2L, y_size = 4L, lo_char = 65L, hi_char = 66L, glyphs = list(A = m_a))
  expect_equal(as.matrix(amiga_glyphs(fnt_g)[["A"]]), matrix(as.integer(m_a), 4L, 2L), ignore_attr = TRUE)
  
  expect_error(new_diskfont(x_size = 0L))
  expect_error(new_diskfont(baseline = 8L, y_size = 8L))
})

test_that("new_font_contents indexes local directories and virtual_path devices", {
  fdir <- file.path(tempdir(), "mytype")
  dir.create(fdir, showWarnings = FALSE)
  on.exit(unlink(fdir, recursive = TRUE), add = TRUE)
  
  write_amiga_raw(new_diskfont("mytype", y_size = 11L), file.path(fdir, "11"))
  write_amiga_raw(new_diskfont("mytype", y_size = 7L), file.path(fdir, "7"))
  writeLines("ignore", file.path(fdir, "readme.txt"))
  
  fc <- new_font_contents(fdir, file_id = "TFCH_ID")
  expect_identical(attr(fc, "file_type"), "font-contents")
  expect_identical(as.integer(fc$fch_NumEntries), 2L)
  expect_identical(vapply(fc$Entries, function(r) as.integer(r$fc_YSize), 0L), c(7L, 11L))
  expect_identical(vapply(fc$Entries, function(r) as.character(r$fc_FileName), ""), c("mytype/7", "mytype/11"))
  
  empty_dir <- file.path(tempdir(), "nofonts")
  dir.create(empty_dir, showWarnings = FALSE)
  on.exit(unlink(empty_dir, recursive = TRUE), add = TRUE)
  expect_error(new_font_contents(empty_dir), "No valid")
  
  skip_if_not_installed("adfExplorer")
  skip_if_not_installed("adfExplorer")
  adf_src <- system.file("example.adz", package = "adfExplorer")
  skip_if_not(nzchar(adf_src) && file.exists(adf_src))
  
  skip_if_not_installed("adfExplorer")
  tmp_adf <- tempfile(fileext = ".adf")
  on.exit(unlink(tmp_adf), add = TRUE)
  dev <- adfExplorer::create_adf_device(tmp_adf, write_protected = FALSE) |>
    adfExplorer::prepare_adf_device()
  on.exit(close(dev), add = TRUE)
  
  dev <- dev |>
    adfExplorer::make_adf_dir("FONTS") |>
    adfExplorer::make_adf_dir("FONTS/demo")
  write_amiga_raw(new_diskfont("demo", y_size = 8L), adfExplorer::virtual_path(dev, "DF0:FONTS/demo/8"))
  write_amiga_raw(new_diskfont("demo", y_size = 10L), adfExplorer::virtual_path(dev, "DF0:FONTS/demo/10"))
  
  vp <- adfExplorer::virtual_path(dev, "DF0:FONTS/demo")
  fc_vp <- new_font_contents(vp)
  expect_identical(attr(fc_vp, "file_type"), "font-contents")
  expect_identical(as.integer(fc_vp$fch_NumEntries), 2L)
  expect_identical(vapply(fc_vp$Entries, function(r) as.character(r$fc_FileName), ""), c("demo/8", "demo/10"))
})
