test_that("as.raster covers indexed, EHB, HAM, direct, raw, and animation objects", {
  # 1. Indexed bitmap
  mat <- matrix(c("#0055AA", "#FFFFFF", "#000000", "#FF8800"), 2, 2)
  bmp <- as_amiga_bitmap(mat, depth = 2L)
  rst <- as.raster(bmp)
  expect_s3_class(rst, "raster")
  expect_identical(dim(rst), c(2L, 2L))
  
  # 2. EHB (Extra Half-Brite: 32-colour palette expanded to 64 half-brightness entries)
  ehb_bmp <- new_amiga_bitmap(matrix(c(0L, 32L), 1, 2), depth = 6L, mode = "ehb", palette = rep("#804020", 32L))
  ehb_rst <- as.raster(ehb_bmp)
  expect_identical(as.matrix(ehb_rst)[1L, 1L], "#804020")
  expect_identical(as.matrix(ehb_rst)[1L, 2L], "#402010")
  
  # 3. Direct 24-bit RGB and HAM6 modes
  dir_bmp <- new_amiga_bitmap(matrix(c(0xFF0000L, 0x00FF00L, 0x0000FFL, 0xFFFFFFL), 2, 2), depth = 24L, mode = "direct")
  expect_identical(as.matrix(as.raster(dir_bmp))[1L, 1L], "#FF0000")
  
  ham_ilbm <- read_amiga_raw(system.file("example-files", "logo-ham6.iff", package = "amigasuite"))
  expect_s3_class(as.raster(ham_ilbm), "raster")
  
  # 4. Animation frame extraction and out-of-range error
  bmp2 <- as_amiga_bitmap(matrix(c("#FF8800", "#000000", "#FFFFFF", "#0055AA"), 2, 2), depth = 2L)
  anim <- new_amiga_animation(list(bmp, bmp2), fps = 25)
  expect_s3_class(as.raster(anim, which = 2L), "raster")
  expect_error(as.raster(anim, which = 0L), "between 1 and 2")
  expect_error(as.raster(anim, which = 3L), "between 1 and 2")
  
  anim_iff <- as_iff(anim)
  expect_s3_class(as.raster(anim_iff, which = 1L), "raster")
})

test_that("plot covers bitmap, sample (mono/stereo/unrated), and raw fallback branches", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  
  # 1. Bitmap plot (direct + via amiga_raw with interpolate = TRUE)
  ilbm <- read_amiga_raw(system.file("example-files", "logo-32colour.iff", package = "amigasuite"))
  expect_invisible(plot(ilbm, interpolate = TRUE))
  
  # 2. Sample plot: mono with sample_rate, stereo, and missing sample_rate fallback
  s_mono <- new_amiga_sample(c(0L, 64L, 127L, -128L), sample_rate = 8363)
  expect_invisible(plot(s_mono))
  
  s_stereo <- new_amiga_sample(matrix(c(0L, 64L, -64L, 32L), ncol = 2L), sample_rate = 11025)
  expect_invisible(plot(s_stereo))
  
  s_norate <- s_mono
  attr(s_norate, "sample_rate") <- NULL
  expect_invisible(plot(s_norate))
  
  # 3. Tracker module (dispatches to sample waveform) and AmigaBASIC (dispatches to raw byte plot)
  mod <- read_amiga_raw(system.file("example-files", "mod.intro", package = "amigasuite"))
  expect_invisible(plot(mod))
  
  bas <- new_amiga_basic('10 PRINT "HELLO"')
  expect_invisible(plot(bas))
})
