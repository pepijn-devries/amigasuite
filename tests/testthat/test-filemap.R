test_that("All test files are fully mapped", {
  skip_on_cran()
  test_files <-
    data.frame(
      path = system.file("example-files", package = "amigasuite"),
      filename = c("system-configuration", "mod.intro", "demo.bas",
                   "ball.shp", "r_logo.shp", "logo-32colour.iff",
                   "logo-ham6.iff", "AmigaFFH.font",
                   file.path("AmigaFFH", "8"),
                   file.path("icons", "disk.info"), "dos-subset.bmap")
    )
  test_files$path[grepl("AmigaFFH", test_files$filename)] <-
    test_path(file.path("fixtures"))
  test_files$filename <- file.path(test_files$path,
                                   test_files$filename)
  skip_if(any(!file.exists(test_files$filename)), "Fixture missing")
  for (i in seq_len(nrow(test_files))) {
    af <- read_amiga_raw(test_files$filename[[i]])
    map <- attr(af, "chunk_map")
    mapped_bytes <- max(map$offset + map$byte_length)
    expect_equal(mapped_bytes, length(af))
    expect_false(inherits(af, "amiga_unknown"))
  }
})

test_that("interpret on root container decodes nested indexed struct_list groups", {
  mod <- read_amiga_raw(system.file("example-files", "mod.intro", package = "amigasuite"))
  root_decoded <- interpret(mod, "root")
  expect_type(root_decoded, "list")
  expect_s3_class(root_decoded$SampleInfo, "data.frame")
  expect_identical(nrow(root_decoded$SampleInfo), 31L)
  expect_identical(length(root_decoded$Patterns), 4L)
})
