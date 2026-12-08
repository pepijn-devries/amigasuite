test_that("System configuration is fully mapped", {
  skip_on_cran()
  name <- "system-configuration"
  path <- test_path("fixtures", name)
  skip_if_not(file.exists(path), paste("Fixture missing:", name))
  expect_true({
    sysconf <- read_amiga_raw(path, "system-configuration")
    map <- attr(sysconf, "chunk_map")
    mapped_bytes <- max(map$offset + map$byte_length)
    mapped_bytes == length(sysconf)
  })
})