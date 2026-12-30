test_that("[[<-.amiga_raw, atomic list coercion, and struct_list resizing work", {
  # 1. [[<-.amiga_raw scalar and nested path replacement
  mod <- read_amiga_raw(system.file("example-files", "mod.intro", package = "amigasuite"))
  mod[["ModuleName"]] <- "TEST MODULE"
  expect_identical(trimws(as.character(mod[["ModuleName"]])), "TEST MODULE")
  
  # 2. Atomic vector coercion (coerce_atomic_list) + extra_edits loop on list expansion
  bas <- new_amiga_basic('10 PRINT "A"')
  bas$Lines <- c('10 x = 1 : PRINT x', '20 END')
  expect_identical(nrow(bas$Lines), 2L)
  expect_true("x" %in% as.character(bas$SymbolTable))
})
