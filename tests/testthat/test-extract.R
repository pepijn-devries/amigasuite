test_that("[[.amiga_raw, names.amiga_raw, and .DollarNames.amiga_raw work cleanly", {
  mod <- read_amiga_raw(system.file("example-files", "mod.intro", package = "amigasuite"))
  
  # [[.amiga_raw by field name and integer node_id
  expect_identical(mod[["ModuleName"]], mod$ModuleName)
  expect_identical(mod[[2L]], mod$ModuleName)
  
  # .DollarNames.amiga_raw tab-completion filtering
  expect_identical(.DollarNames(mod, "^Sample"), c("SampleInfo", "Samples"))
  expect_identical(.DollarNames(mod), names(mod))
  
  # names.amiga_raw early return when chunk_map is missing
  bare <- mod
  attr(bare, "chunk_map") <- NULL
  expect_identical(names(bare), character(0))
})
