test_that("print.amiga_raw formats headers, fields, and unknown files cleanly", {
  mod <- read_amiga_raw(system.file("example-files", "mod.intro", package = "amigasuite"))
  expect_invisible(expect_output(print(mod), "<amiga_tracker_module"))
  expect_output(print(mod), "Source: mod\\.intro")
  
  # Object without source_path omits Source line cleanly
  mod_nosrc <- mod
  attr(mod_nosrc, "source_path") <- NA_character_
  out_nosrc <- capture.output(print(mod_nosrc))
  expect_false(any(grepl("^Source:", out_nosrc)))
  
  # Unknown format falls back cleanly
  unk <- read_amiga_raw(
    system.file("example-files", "mod.intro", package = "amigasuite"),
    file_type = "unknown"
  )
  expect_invisible(expect_output(print(unk), "<amiga_unknown"))
})

test_that("print.amiga_val and print.amiga_struct_list format values and collections", {
  mod <- read_amiga_raw(system.file("example-files", "mod.intro", package = "amigasuite"))
  sc <- read_amiga_raw(system.file("example-files", "system-configuration", package = "amigasuite"))
  
  # Scalar and factor/lookup amiga_val
  expect_invisible(expect_output(print(mod$ModuleName), "<amiga_val"))
  expect_invisible(expect_output(print(sc$PrinterPort), "<amiga_val"))
  expect_invisible(expect_output(print(sc$PrintFlags), "<amiga_val"))
  
  # Struct list (Patterns and Samples)
  expect_invisible(expect_output(print(mod$Patterns), "<amiga_struct_list"))
  expect_output(print(mod$Patterns), "4")
})

test_that("print.amiga_bitmap and plot.amiga_bitmap work without leaving plot artifacts", {
  ic <- read_amiga_raw(
    system.file("example-files", "icons", "disk.info", package = "amigasuite"),
    file_type = "workbench-icon"
  )
  bmp <- ic$FirstImageData
  
  expect_invisible(expect_output(print(bmp), "<amiga_bitmap"))
  
  # Plot to an offscreen device so no Rplots.pdf is left behind
  tmp_pdf <- tempfile(fileext = ".pdf")
  on.exit({
    if (grDevices::dev.cur() > 1L) grDevices::dev.off()
    unlink(tmp_pdf)
  }, add = TRUE)
  
  grDevices::pdf(tmp_pdf)
  expect_invisible(plot(bmp))
  expect_invisible(plot(bmp, interpolate = TRUE))
})

test_that("print.amiga_sample and summary.amiga_sample handle non-empty and empty samples", {
  mod <- read_amiga_raw(system.file("example-files", "mod.intro", package = "amigasuite"))
  
  # Non-empty looped sample
  s1 <- mod$Samples[[1L]]$Sample
  expect_invisible(expect_output(print(s1), "<amiga_sample"))
  expect_identical(summary(s1)$frames, 1040L)
  
  # Empty 0-frame sample
  s5 <- mod$Samples[[5L]]$Sample
  expect_invisible(expect_output(print(s5), "<amiga_sample"))
  expect_identical(summary(s5)$frames, 0L)
})

test_that("print.amiga_glyphs formats short and truncated glyph collections", {
  ic <- read_amiga_raw(
    system.file("example-files", "icons", "disk.info", package = "amigasuite"),
    file_type = "workbench-icon"
  )
  g1 <- slice_amiga_bitmap(ic$FirstImageData, 0L, 8L, height = 8L)[[1L]]
  attr(g1, "depth") <- 1L
  
  # Short collection (<= 12 glyphs, no ellipsis)
  gl_short <- amiga_glyphs(list(g1, g1, g1), lo_char = 65L)
  out_short <- capture.output(print(gl_short))
  expect_true(any(grepl("<amiga_glyphs: 3 glyphs", out_short)))
  expect_false(any(grepl("\\.\\.\\.", out_short)))
  
  # Long collection (> 12 glyphs, shows trailing ellipsis)
  gl_long <- amiga_glyphs(rep(list(g1), 15L), lo_char = 65L)
  out_long <- capture.output(print(gl_long))
  expect_true(any(grepl("<amiga_glyphs: 15 glyphs", out_long)))
  expect_true(any(grepl("\\.\\.\\.", out_long)))
})

test_that("print.amiga_raw tree mode and print.amiga_struct_list cover all branches", {
  mod <- read_amiga_raw(system.file("example-files", "mod.intro", package = "amigasuite"))
  
  # tree = TRUE covers print_chunk_tree (run_len > 1L, scalar, nested struct, max_depth, and leaf stop)
  out_tree1 <- capture.output(print(mod, tree = TRUE, max_depth = 1L))
  expect_true(any(grepl("Structure:", out_tree1)))
  expect_true(any(grepl("SampleInfo\\[1\\.\\.31\\]", out_tree1)))
  
  out_tree3 <- capture.output(print(mod, tree = TRUE, max_depth = 3L))
  expect_true(any(grepl("Length", out_tree3)))
  
  # print.amiga_struct_list: non-list elements, max_items truncation, and fallback header
  expect_output(print(mod$Patterns), "\\[1\\] <")
  expect_output(print(mod$Samples, max_items = 2L), "\\.\\.\\. and 29 more entries")
  
  no_ctype <- mod$Patterns
  attr(no_ctype, "chunk_type") <- NULL
  expect_output(print(no_ctype), "<amiga_struct_list \\(")
  
  # IFF Chunks cover ChunkID + ChunkSize branch in print.amiga_struct_list
  iff_files <- list.files(system.file("example-files", package = "amigasuite"), pattern = "\\.(iff|ilbm|8svx)$", full.names = TRUE)
  if (length(iff_files) > 0L) {
    iff_obj <- read_amiga_raw(iff_files[1L])
    if ("Chunks" %in% names(iff_obj)) {
      expect_output(print(iff_obj$Chunks), "\\[1\\] [A-Z0-9]{4}")
    }
  }
})
