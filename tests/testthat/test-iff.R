test_that("as_iff round-trips bitmaps across display modes, compression, and brushes", {
  set.seed(42L)
  pal_src <- sprintf("#%02X%02X%02X", sample(0:255, 64), sample(0:255, 64), sample(0:255, 64))
  pix <- matrix(sample(pal_src, 13L * 5L, replace = TRUE), nrow = 5L, ncol = 13L)
  
  for (m in c("indexed", "ehb", "ham6", "ham8", "direct")) {
    for (cmp in c("byterun1", "none")) {
      bmp <- as_amiga_bitmap(pix, mode = m)
      iff <- as_iff(bmp, compression = cmp)
      dec <- as_amiga_bitmap(iff)
      
      expect_s3_class(iff, "amiga_iff_ilbm")
      expect_equal(as.matrix(dec), as.matrix(bmp), ignore_attr = TRUE)
      expect_identical(attr(dec, "mode"), attr(bmp, "mode"))
      expect_identical(attr(dec, "depth"), attr(bmp, "depth"))
      if (identical(m, "direct")) {
        expect_null(attr(dec, "palette"))
      } else if (identical(m, "ehb")) {
        expect_length(attr(dec, "palette"), 64L)
      } else {
        expect_identical(attr(dec, "palette"), attr(bmp, "palette"))
      }
    }
  }
  
  # Deluxe Paint IV brush mode with GRAB hotspot and TransparentColor
  bmp_brush <- as_amiga_bitmap(pix, depth = 3L, mode = "indexed")
  iff_brush <- as_iff(bmp_brush, brush = TRUE, grab = c(4L, 2L), transparent_color = 3L)
  cm_b <- chunk_map(iff_brush)
  expect_true("GRAB" %in% cm_b$chunk_type)
  expect_false("CAMG" %in% cm_b$chunk_type)
  expect_identical(
    as.integer(interpret(iff_brush, cm_b$node_id[cm_b$chunk_type == "GRAB" & cm_b$field_name == "X"][1L])),
    4L
  )
  expect_identical(
    as.integer(interpret(iff_brush, cm_b$node_id[cm_b$chunk_type == "GRAB" & cm_b$field_name == "Y"][1L])),
    2L
  )
  expect_identical(
    as.integer(interpret(iff_brush, cm_b$node_id[cm_b$chunk_type == "BMHD" & cm_b$field_name == "TransparentColor"][1L])),
    3L
  )
  expect_equal(as.matrix(as_amiga_bitmap(iff_brush)), as.matrix(bmp_brush), ignore_attr = TRUE)
  
  # Aspect ratio round-trips across aspect_to_pair() branches
  for (asp in c(2.0, 0.5, 1.4, 0.75)) {
    bmp_asp <- as_amiga_bitmap(pix[1:2, 1:4], depth = 2L, pixel_aspect = asp)
    dec_asp <- as_amiga_bitmap(as_iff(bmp_asp))
    expect_equal(attr(dec_asp, "pixel_aspect"), asp, tolerance = 0.06)
  }
})

test_that("bundled example ILBM files parse and decode accurately", {
  p32 <- system.file("example-files", "logo-32color.iff", package = "amigasuite")
  pham <- system.file("example-files", "logo-ham6.iff", package = "amigasuite")

  iff32 <- read_amiga_raw(p32)
  iffham <- read_amiga_raw(pham)
  
  expect_s3_class(iff32, c("amiga_iff_ilbm", "amiga_iff", "amiga_raw"))
  expect_s3_class(iffham, c("amiga_iff_ilbm", "amiga_iff", "amiga_raw"))
  expect_true(all(c("ChunkID", "ChunkSize", "FormType", "Chunks") %in% names(iff32)))
  
  bmp32 <- as_amiga_bitmap(iff32)
  bmpham <- as_amiga_bitmap(iffham)
  
  expect_s3_class(bmp32, "amiga_bitmap")
  expect_identical(attr(bmp32, "depth"), 5L)
  expect_identical(attr(bmp32, "mode"), "indexed")
  expect_length(attr(bmp32, "palette"), 32L)
  
  expect_s3_class(bmpham, "amiga_bitmap")
  expect_identical(attr(bmpham, "depth"), 6L)
  expect_identical(attr(bmpham, "mode"), "ham6")
  expect_length(attr(bmpham, "palette"), 16L)
  
  rst32 <- grDevices::as.raster(bmp32)
  rstham <- grDevices::as.raster(bmpham)
  expect_identical(dim(rst32), dim(bmp32))
  expect_identical(dim(rstham), dim(bmpham))
  
  tmp <- tempfile(fileext = ".iff")
  on.exit(unlink(tmp), add = TRUE)
  write_amiga_raw(iff32, tmp)
  expect_identical(as.raw(read_amiga_raw(tmp)), as.raw(iff32))
})
