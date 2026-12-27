test_that("tracker-module reads header, SampleInfo, Patterns, and Samples", {
  fl <- system.file("example-files", "mod.intro", package = "amigasuite")
  mod <- read_amiga_raw(fl, "tracker-module")
  
  expect_s3_class(mod, "amiga_raw")
  expect_identical(attr(mod, "file_type"), "tracker-module")
  expect_identical(as.character(mod$TrackerFlag), "M.K.")
  expect_identical(as.integer(mod$PatternOrderLength), 9L)
  expect_length(mod$PatternOrder, 128L)
  
  si <- mod$SampleInfo
  expect_s3_class(si, "data.frame")
  expect_identical(nrow(si), 31L)
  expect_true(all(c("Name", "Length", "Finetune", "Volume", "Wloopstart", "Wloopend") %in% names(si)))
  expect_identical(as.integer(si$Length[1L]), 520L)
  
  pats <- mod$Patterns
  expect_s3_class(pats, "amiga_struct_list")
  expect_length(pats, 4L)
  
  p1 <- pats[[1L]]$Pattern
  expect_s3_class(p1, "data.frame")
  expect_identical(nrow(p1), 256L)
  expect_identical(names(p1), c("row", "channel", "note", "period", "sample", "effect"))
  expect_identical(range(p1$row), c(1L, 64L))
  expect_identical(range(p1$channel), c(1L, 4L))
  
  s1 <- mod$Samples[[1L]]$Sample
  expect_s3_class(s1, "amiga_sample")
  expect_identical(nrow(s1), 1040L)
  expect_identical(ncol(s1), 1L)
  expect_identical(attr(s1, "bit_depth"), 8L)
  expect_true(isTRUE(attr(s1, "loop")))
  expect_identical(attr(s1, "loop_start"), 762L)
  expect_identical(attr(s1, "loop_length"), 276L)
})

test_that("tracker-module header and SampleInfo edits round-trip cleanly", {
  fl <- system.file("example-files", "mod.intro", package = "amigasuite")
  mod <- read_amiga_raw(fl, "tracker-module")
  
  mod$ModuleName <- "Test Intro Mod"
  expect_identical(as.character(mod$ModuleName), "Test Intro Mod")
  
  si <- mod$SampleInfo
  si$Volume[1L] <- 32L
  si$Finetune[1L] <- -4L
  mod$SampleInfo <- si
  
  expect_identical(as.integer(mod$SampleInfo$Volume[1L]), 32L)
  expect_identical(as.integer(mod$SampleInfo$Finetune[1L]), -4L)
  expect_equal(attr(mod$Samples[[1L]]$Sample, "volume"), 0.5)
  expect_equal(attr(mod$Samples[[1L]]$Sample, "sample_rate"), 8287 * 2^(-4 / 96), tolerance = 1e-4)
})

test_that("tracker_pattern cells edit and round-trip through ProTracker encoding", {
  fl <- system.file("example-files", "mod.intro", package = "amigasuite")
  mod <- read_amiga_raw(fl, "tracker-module")
  
  pat <- mod$Patterns[[1L]]$Pattern
  pat$note[1L] <- "C-3"
  pat$sample[1L] <- 2L
  pat$effect[1L] <- "C20"
  mod$Patterns[[1L]]$Pattern <- pat
  
  pat_after <- mod$Patterns[[1L]]$Pattern
  expect_identical(as.character(pat_after$note[1L]), "C-3")
  expect_identical(as.integer(pat_after$period[1L]), 214L)
  expect_identical(as.integer(pat_after$sample[1L]), 2L)
  expect_identical(as.character(pat_after$effect[1L]), "C20")
})

test_that("tracker-module Patterns expand and shrink while keeping Samples intact", {
  fl <- system.file("example-files", "mod.intro", package = "amigasuite")
  mod <- read_amiga_raw(fl, "tracker-module")
  orig_s1 <- as.integer(mod$Samples[[1L]]$Sample)
  
  # Grow from 4 to 5 patterns
  mod$Patterns <- mod$Patterns[c(1:4, 4L)]
  expect_length(mod$Patterns, 5L)
  expect_identical(as.integer(mod$PatternOrderLength), 10L)
  expect_identical(as.integer(mod$PatternOrder[10L]), 4L)
  expect_equal(mod$Patterns[[5L]]$Pattern, mod$Patterns[[4L]]$Pattern, ignore_attr = c("node_id", "path"))
  expect_identical(as.integer(mod$Samples[[1L]]$Sample), orig_s1)
  
  # Shrink from 5 down to 3 patterns
  mod$Patterns <- mod$Patterns[1:3]
  expect_length(mod$Patterns, 3L)
  expect_true(max(utils::head(mod$PatternOrder, mod$PatternOrderLength)) <= 2L)
  expect_identical(as.integer(mod$Samples[[1L]]$Sample), orig_s1)
})

test_that("tracker-module amiga_sample replacement updates SampleInfo$Length", {
  fl <- system.file("example-files", "mod.intro", package = "amigasuite")
  mod <- read_amiga_raw(fl, "tracker-module")
  
  expect_identical(nrow(mod$Samples[[5L]]$Sample), 0L)
  mod$Samples[[5L]]$Sample <- mod$Samples[[1L]]$Sample
  
  expect_identical(nrow(mod$Samples[[5L]]$Sample), 1040L)
  expect_identical(as.integer(mod$SampleInfo$Length[5L]), 520L)
  expect_identical(as.integer(mod$Samples[[5L]]$Sample), as.integer(mod$Samples[[1L]]$Sample))
})

test_that("tracker-module rejects invalid pattern or sample values", {
  fl <- system.file("example-files", "mod.intro", package = "amigasuite")
  mod <- read_amiga_raw(fl, "tracker-module")
  
  bad_pat <- mod$Patterns[[1L]]$Pattern
  bad_pat$effect[1L] <- "ZZ"
  expect_error(mod$Patterns[[1L]]$Pattern <- bad_pat)
  
  bad_pat2 <- mod$Patterns[[1L]]$Pattern
  bad_pat2$sample[1L] <- 99L
  expect_error(mod$Patterns[[1L]]$Pattern <- bad_pat2)
})
