test_that("as_amiga_sample coerces supported objects and rejects raw/unsupported files", {
  # 1. Default numeric/integer vector and identity method
  s_vec <- as_amiga_sample(c(0L, 64L, 127L, 0L, -128L, -64L), sample_rate = 8363)
  expect_s3_class(s_vec, "amiga_sample")
  expect_identical(as_amiga_sample(s_vec), s_vec)
  expect_error(as_amiga_sample(as.raw(c(0x00, 0x7f))), "integer")
  
  # 2. IFF 8SVX and 16SV round-trip via as_iff() -> as_amiga_sample()
  iff8 <- as_iff(s_vec)
  expect_s3_class(iff8, "amiga_iff_8svx")
  expect_equal(as.integer(as_amiga_sample(iff8)), as.integer(s_vec))
  
  s16 <- new_amiga_sample(c(0L, 16000L, 32767L, -32768L), sample_rate = 22050, bit_depth = 16L)
  iff16 <- as_iff(s16)
  expect_s3_class(iff16, "amiga_iff_16sv")
  expect_equal(as.integer(as_amiga_sample(iff16)), as.integer(s16))
  
  # 3. ProTracker module (default non-empty slot + explicit which + bounds check)
  mod <- read_amiga_raw(system.file("example-files", "mod.intro", package = "amigasuite"))
  mod_smp <- as_amiga_sample(mod)
  expect_s3_class(mod_smp, "amiga_sample")
  expect_gt(nrow(mod_smp), 0L)
  expect_s3_class(as_amiga_sample(mod, which = 1L), "amiga_sample")
  expect_error(as_amiga_sample(mod, which = 99L), "between 1 and 31")
  
  # 4. Unsupported amiga_raw subtypes fail cleanly (for plot.amiga_raw fallback)
  bas <- new_amiga_basic('10 PRINT "HELLO"')
  expect_error(as_amiga_sample(bas), "not integer")
})
