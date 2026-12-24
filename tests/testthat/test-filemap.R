test_that("All test files are fully mapped", {
  skip_on_cran()
  test_files <-
    data.frame(
      path = system.file("example-files", package = "amigasuite"),
      filename = c("system-configuration", "mod.intro", "demo.bas",
                   "ball.shp", "r_logo.shp", "ilbm8lores.iff", "AmigaFFH.font",
                   file.path("AmigaFFH", "8"),
                   file.path("icons", "disk.info")),
      format = c("system-configuration", "tracker-module", "amiga-basic",
                 "amiga-basic-shape", "amiga-basic-shape", "iff",
                 "font-contents", "diskfont", "workbench-icon")
    )
  test_files$path[grepl("\\.iff$|AmigaFFH", test_files$filename)] <-
    test_path(file.path("fixtures"))
  test_files$filename <- file.path(test_files$path,
                                   test_files$filename)
  skip_if(any(!file.exists(test_files$filename)), "Fixture missing")
  expect_true({
    result <- TRUE
    for (i in seq_len(nrow(test_files))) {
      af <- read_amiga_raw(test_files$filename[[i]],
                           test_files$format[[i]])
      map <- attr(af, "chunk_map")
      mapped_bytes <- max(map$offset + map$byte_length)
      result <- result && mapped_bytes == length(af)
      if (!result) break
    }
    result
  })
})