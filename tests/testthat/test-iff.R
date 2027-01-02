get_iff_body <- function(iff) {
  cm <- chunk_map(iff)
  nid <- cm$node_id[cm$chunk_type == "BODY" & cm$field_name == "Data"][1L]
  interpret(iff, nid)
}

test_that("as_iff round-trips bitmaps across display modes, compression, and brushes", {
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
  iff_brush <- as_iff(bmp_brush, brush = TRUE, grab = c(4L, 2L), transparent_colour = 3L)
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
  p32 <- system.file("example-files", "logo-32colour.iff", package = "amigasuite")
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

test_that("8SVX and 16SV audio round-trip across mono, stereo, loops, and delta compression", {
  # 1. 8-bit mono with loop points and volume
  wav8 <- c(-120L, -60L, 0L, 64L, 127L, 32L, -16L, -80L)
  s8 <- new_amiga_sample(wav8, sample_rate = 11025, bit_depth = 8L,
                         loop = TRUE, loop_start = 2L, loop_length = 4L, volume = 0.5)
  iff8 <- as_iff(s8)
  expect_s3_class(iff8, "amiga_iff_8svx")
  expect_false("CHAN" %in% chunk_map(iff8)$chunk_type)
  
  dec8 <- get_iff_body(iff8)
  expect_s3_class(dec8, "amiga_sample")
  expect_identical(as.vector(dec8), wav8)
  expect_identical(attr(dec8, "bit_depth"), 8L)
  expect_equal(attr(dec8, "sample_rate"), 11025)
  expect_true(attr(dec8, "loop"))
  expect_identical(attr(dec8, "loop_start"), 2L)
  expect_identical(attr(dec8, "loop_length"), 4L)
  expect_equal(attr(dec8, "volume"), 0.5, tolerance = 1e-4)
  
  # 2. 16-bit stereo (CHAN = 6)
  wav16 <- cbind(c(-30000L, -500L, 1200L, 28000L), c(15000L, 0L, -12345L, 32000L))
  s16 <- new_amiga_sample(wav16, sample_rate = 22050, bit_depth = 16L, loop = FALSE)
  iff16 <- as_iff(s16)
  expect_s3_class(iff16, "amiga_iff_16sv")
  expect_true("CHAN" %in% chunk_map(iff16)$chunk_type)
  
  dec16 <- get_iff_body(iff16)
  expect_equal(dec16, wav16, ignore_attr = TRUE)
  expect_identical(attr(dec16, "bit_depth"), 16L)
  expect_false(attr(dec16, "loop"))
  
  # 3. Synthetic 8SVX Fibonacci (SCompression = 1) and Exponential (SCompression = 2) delta streams
  mk_delta_8svx <- function(comp_code, payload_bytes) {
    vhdr <- c(
      writeBin(c(4L, 0L, 0L), raw(), size = 4L, endian = "big"),
      writeBin(8363L, raw(), size = 2L, endian = "big"),
      as.raw(c(1L, comp_code)),
      writeBin(65536L, raw(), size = 4L, endian = "big")
    )
    body_raw <- c(as.raw(c(0L, 10L)), as.raw(payload_bytes))
    inner <- c(
      charToRaw("8SVX"),
      charToRaw("VHDR"), writeBin(20L, raw(), size = 4L, endian = "big"), vhdr,
      charToRaw("BODY"), writeBin(length(body_raw), raw(), size = 4L, endian = "big"), body_raw
    )
    amigasuite:::new_amiga_raw(c(charToRaw("FORM"), writeBin(length(inner), raw(), size = 4L, endian = "big"), inner), file_type = "iff")
  }
  
  # Fib nibble 9 (+1) and 7 (-1) => byte 0x97; initial 10 -> 11, 10
  dec_fib <- get_iff_body(mk_delta_8svx(1L, 0x97L))
  expect_identical(as.vector(dec_fib), c(11L, 10L))
  expect_identical(attr(dec_fib, "compression"), "fibonacci")
  
  # Exp nibble 9 (+1) and 7 (-1) => byte 0x97; initial 10 -> 11, 10
  dec_exp <- get_iff_body(mk_delta_8svx(2L, 0x97L))
  expect_identical(as.vector(dec_exp), c(11L, 10L))
  expect_identical(attr(dec_exp, "compression"), "exponential")
  
  # Exercise string/factor SCompression context paths in cpp_decode_chunk()
  raw_delta <- as.raw(c(0L, 10L, 0x97L))
  dec_str_fib <- amigasuite:::cpp_decode_chunk(raw_delta, 0, 3, "amiga_sample", FALSE, list(bits = 8L, SCompression = "FIBONACCI"))
  dec_fac_exp <- amigasuite:::cpp_decode_chunk(raw_delta, 0, 3, "amiga_sample", FALSE, list(bits = 8L, SCompression = factor("EXPONENTIAL")))
  expect_identical(attr(dec_str_fib, "compression"), "fibonacci")
  expect_identical(attr(dec_fac_exp, "compression"), "exponential")
})

test_that("ANIM animations and amiga_animation S3 methods round-trip and validate", {
  pal <- c("#000000", "#FFFFFF", "#FF0000", "#00FF00")
  f1 <- as_amiga_bitmap(matrix(c("#000000", "#FFFFFF", "#FF0000", "#00FF00"), 4L, 4L), depth = 2L, palette = pal)
  f2 <- as_amiga_bitmap(matrix(c("#FFFFFF", "#000000", "#00FF00", "#FF0000"), 4L, 4L), depth = 2L, palette = pal)
  f3 <- as_amiga_bitmap(matrix(c("#FF0000", "#00FF00", "#000000", "#FFFFFF"), 4L, 4L), depth = 2L, palette = pal)
  
  # 1. Mode 5 (op5) looped PAL animation round-trip + DPAN loop-tail trimming
  anim_loop <- new_amiga_animation(list(f1, f2, f3), fps = 25, loop = TRUE, compression = "op5")
  expect_invisible(validate_amiga_animation(anim_loop))
  expect_output(print(anim_loop), "<amiga_animation: 3 frames, 4 x 4 px, depth 2, mode 'indexed', 25 fps")
  
  iff_anim <- as_iff(anim_loop, video_standard = "PAL")
  expect_s3_class(iff_anim, "amiga_iff_anim")
  
  dec_trimmed <- as_amiga_animation(iff_anim, video_standard = "PAL", trim_loop = TRUE)
  expect_length(dec_trimmed, 3L)
  expect_equal(attr(dec_trimmed, "fps"), 25)
  expect_true(attr(dec_trimmed, "loop"))
  for (k in 1:3) {
    expect_equal(as.matrix(dec_trimmed[[k]]), as.matrix(anim_loop[[k]]), ignore_attr = TRUE)
  }
  
  # Untrimmed read exposes the 2 double-buffered loop-bridging tail frames (5 total)
  dec_raw <- as_amiga_animation(iff_anim, video_standard = "PAL", trim_loop = FALSE)
  expect_length(dec_raw, 5L)
  
  # 2. Uncompressed (compression = "none") + NTSC (60 Hz) + single-frame looped edge case
  anim_ntsc <- new_amiga_animation(list(f1, f2), fps = 30, loop = FALSE, compression = "none")
  iff_ntsc <- as_iff(anim_ntsc, body_compression = "none", video_standard = "NTSC")
  dec_ntsc <- as_amiga_animation(iff_ntsc, video_standard = "NTSC")
  expect_length(dec_ntsc, 2L)
  expect_equal(attr(dec_ntsc, "fps"), 30)
  expect_false(attr(dec_ntsc, "loop"))
  
  anim_1f <- as_amiga_animation(f1, fps = 50, loop = TRUE, compression = "op5")
  expect_length(as_amiga_animation(as_iff(anim_1f)), 1L)
  
  # 3. Subsetting ([), concatenation (c), list coercion, and per-frame fps
  anim_var <- new_amiga_animation(list(f1, f2, f3), fps = c(10, 25, 50), loop = FALSE)
  expect_output(print(anim_var), "10\\.\\.50 fps")
  sub_a <- anim_var[c(1L, 3L)]
  expect_length(sub_a, 2L)
  expect_identical(attr(sub_a, "fps"), c(10, 50))
  expect_error(anim_var[0L], "Cannot subset")
  
  comb_a <- c(sub_a, f2, list(as.matrix(f3)))
  expect_length(comb_a, 4L)
  expect_error(amigasuite:::c.amiga_animation(), "At least one object")
  
  from_list <- as_amiga_animation(list(f1, as.matrix(f2)), palette = pal, depth = 2L)
  expect_length(from_list, 2L)
  expect_identical(as_amiga_animation(from_list), from_list)
  
  # 4. Validation error paths
  expect_error(validate_amiga_animation(list(f1)), "amiga_animation")
  bad_dim <- as_amiga_bitmap(matrix("#000000", 2L, 4L), depth = 2L, palette = pal)
  expect_error(new_amiga_animation(list(f1, bad_dim)), "dimensions")
  bad_depth <- as_amiga_bitmap(matrix("#000000", 4L, 4L), depth = 1L, palette = pal[1:2])
  expect_error(new_amiga_animation(list(f1, bad_depth)), "depth/mode")
  bad_pal <- as_amiga_bitmap(matrix("#000000", 4L, 4L), depth = 2L, palette = rev(pal))
  expect_error(new_amiga_animation(list(f1, bad_pal)), "palette")
})

test_that("IFF LIST/PROP/CAT containers, stencil masks, odd-byte padding, and error guards work", {
  # 1. Synthetic ILBM with Masking = 1 (interleaved stencil plane) and odd-length ANNO chunk
  bmp <- as_amiga_bitmap(matrix(c("#000000", "#FFFFFF", "#FF0000", "#00FF00"), 2L, 2L), depth = 2L)
  iff_base <- as_iff(bmp, compression = "none")
  cm_base <- chunk_map(iff_base)
  raw_base <- as.raw(iff_base)
  
  bmhd_off <- cm_base$offset[cm_base$chunk_type == "BMHD" & cm_base$field_name == "ChunkData"][1L]
  bmhd_raw <- raw_base[(bmhd_off + 1L):(bmhd_off + 20L)]
  bmhd_raw[10L] <- as.raw(1L) # Masking = 1 (mskHasMask)
  
  cmap_off <- cm_base$offset[cm_base$chunk_type == "CMAP" & cm_base$field_name == "ChunkData"][1L]
  cmap_len <- cm_base$byte_length[cm_base$chunk_type == "CMAP" & cm_base$field_name == "ChunkData"][1L]
  cmap_raw <- raw_base[(cmap_off + 1L):(cmap_off + cmap_len)]
  
  body_off <- cm_base$offset[cm_base$chunk_type == "BODY" & cm_base$field_name == "Data"][1L]
  body_len <- cm_base$byte_length[cm_base$chunk_type == "BODY" & cm_base$field_name == "Data"][1L]
  body_raw <- raw_base[(body_off + 1L):(body_off + body_len)]
  # Interleave a 2-byte mask plane (0xC0, 0x00) after each 4-byte (2-plane) scanline
  body_masked <- c(body_raw[1:4], as.raw(c(0xC0, 0x00)), body_raw[5:8], as.raw(c(0xC0, 0x00)))
  anno_txt <- charToRaw("OddText") # 7 bytes -> requires 1 pad byte
  
  ilbm_inner <- c(
    charToRaw("ILBM"),
    charToRaw("BMHD"), writeBin(20L, raw(), size = 4L, endian = "big"), bmhd_raw,
    charToRaw("CMAP"), writeBin(length(cmap_raw), raw(), size = 4L, endian = "big"), cmap_raw,
    charToRaw("ANNO"), writeBin(length(anno_txt), raw(), size = 4L, endian = "big"), anno_txt, as.raw(0L),
    charToRaw("BODY"), writeBin(length(body_masked), raw(), size = 4L, endian = "big"), body_masked
  )
  ilbm_form <- c(charToRaw("FORM"), writeBin(length(ilbm_inner), raw(), size = 4L, endian = "big"), ilbm_inner)
  iff_masked <- amigasuite:::new_amiga_raw(ilbm_form, file_type = "iff")
  expect_equal(as.matrix(as_amiga_bitmap(iff_masked)), as.matrix(bmp), ignore_attr = TRUE)
  
  # 2. CAT container wrapping two FORM ILBM sub-forms
  cat_inner <- c(charToRaw("    "), ilbm_form, ilbm_form)
  cat_iff <- amigasuite:::new_amiga_raw(c(charToRaw("CAT "), writeBin(length(cat_inner), raw(), size = 4L, endian = "big"), cat_inner), file_type = "iff")
  expect_s3_class(cat_iff, "amiga_iff")
  expect_identical(sum(chunk_map(cat_iff)$chunk_type == "BODY" & chunk_map(cat_iff)$field_name == "Data"), 2L)
  
  # 3. Error guards for missing BODY, invalid animation attributes, and malformed IFFs
  no_body_inner <- c(charToRaw("ILBM"), charToRaw("BMHD"), writeBin(20L, raw(), size = 4L, endian = "big"), bmhd_raw)
  no_body_iff <- amigasuite:::new_amiga_raw(c(charToRaw("FORM"), writeBin(length(no_body_inner), raw(), size = 4L, endian = "big"), no_body_inner), file_type = "iff")
  expect_error(as_amiga_bitmap(no_body_iff), "No BODY chunk")
  expect_error(new_amiga_animation(list()), "at least one")
  bad_anim <- structure(list(bmp), fps = -5, loop = TRUE, compression = "op5", class = c("amiga_animation", "list"))
  expect_error(validate_amiga_animation(bad_anim), "fps")
  bad_anim_loop <- structure(list(bmp), fps = 50, loop = NA, compression = "op5", class = c("amiga_animation", "list"))
  expect_error(validate_amiga_animation(bad_anim_loop), "loop")
  bad_anim_comp <- structure(list(bmp), fps = 50, loop = TRUE, compression = "bad", class = c("amiga_animation", "list"))
  expect_error(validate_amiga_animation(bad_anim_comp), "compression")
  # Character coercion to FORM FTXT (odd-byte padding, collapse, metadata chunks, validation)
  ftxt <- as_iff(c("First", "Second"), chunk_type = "CHRS", collapse = TRUE)
  expect_identical(as.character(ftxt$FormType), "FTXT")
  expect_identical(as.character(ftxt$Chunks[[1L]]$ChunkData$Text), "First\nSecond")
  expect_equal(length(as.raw(ftxt)) %% 2L, 0L)
  
  auth_iff <- as_iff("Author Name", chunk_type = "AUTH", form_type = "FTXT")
  expect_identical(as.character(auth_iff$Chunks[[1L]]$ChunkID), "AUTH")
  expect_error(as_iff("Text", form_type = "NOPE"), "valid IFF FormTypes")
  expect_error(as_iff(c("Valid", NA_character_)), "cannot contain NA")
})

test_that("in-place iff_body replacement and Fibonacci 8SVX encoding work", {
  # 1. Replace ILBM BODY in place via $Chunks (exercises iff_body -> amiga_bitmap & raw)
  bmp1 <- as_amiga_bitmap(matrix(c("#000000", "#FFFFFF", "#000000", "#FFFFFF"), 2L, 2L), depth = 1L)
  bmp2 <- as_amiga_bitmap(matrix(c("#FFFFFF", "#000000", "#FFFFFF", "#000000"), 2L, 2L), depth = 1L)
  iff_img <- as_iff(bmp1, compression = "none")
  
  iff_img$Chunks[[4L]]$ChunkData$Data <- bmp2
  expect_equal(as.matrix(as_amiga_bitmap(iff_img)), as.matrix(bmp2), ignore_attr = TRUE)
  
  # Raw replacement and invalid type guard on iff_body
  raw_body1 <- amigasuite:::cpp_encode_chunk(bmp1, "iff_body", NA_real_, NULL)
  expect_type(raw_body1, "raw")
  iff_img$Chunks[[4L]]$ChunkData$Data <- raw_body1
  expect_equal(as.matrix(as_amiga_bitmap(iff_img)), as.matrix(bmp1), ignore_attr = TRUE)
  expect_error(amigasuite:::cpp_encode_chunk(123L, "iff_body", NA_real_, NULL), "Unsupported value type")
  
  # 2. Replace 8SVX BODY in place (exercises iff_body -> amiga_sample & Fibonacci compression)
  s_plain <- new_amiga_sample(c(0L, 10L, 25L, 40L), sample_rate = 8363, bit_depth = 8L)
  s_fib <- new_amiga_sample(c(0L, 10L, 25L, 40L), sample_rate = 8363, bit_depth = 8L, compression = "fibonacci")
  iff_aud <- as_iff(s_plain)
  vhdr_raw <- as.raw(iff_aud)[13:32]
  vhdr_raw[16L] <- as.raw(1L) # SCompression = 1 (fibonacci)
  
  enc_fib <- amigasuite:::cpp_encode_chunk(
    s_fib, "iff_body", NA_real_,
    list(fields = list(FormType = charToRaw("8SVX"), VHDR = vhdr_raw))
  )
  expect_type(enc_fib, "raw")
  expect_length(enc_fib, 4L) # 2-byte header + 2 packed nibble bytes for 4 samples
})

test_that("ANIM Op 5 vertical repeat runs (code == 0) encode and decode cleanly", {
  pal <- c("#000000", "#FFFFFF")
  m1 <- matrix("#000000", nrow = 6L, ncol = 8L)
  m2 <- m1
  m2[2:5, 1:8] <- "#FFFFFF" # 4 consecutive identical changed rows (0xFF) triggers Op 5 code == 0
  
  bmp2 <- as_amiga_bitmap(m2, depth = 1L, palette = pal)
  anim_rep <- new_amiga_animation(
    list(as_amiga_bitmap(m1, depth = 1L, palette = pal), bmp2),
    fps = 25, loop = FALSE, compression = "op5"
  )
  dec_rep <- as_amiga_animation(as_iff(anim_rep))
  expect_equal(as.matrix(dec_rep[[2L]]), as.matrix(bmp2), ignore_attr = TRUE)
})
