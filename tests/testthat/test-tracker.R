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

test_that("new_tracker_module creates valid default 31-sample ProTracker module", {
  mod <- new_tracker_module(name = "AMIGA SUITE TEST", n_patterns = 2L)
  
  expect_s3_class(mod, "amiga_raw")
  expect_identical(attr(mod, "file_type"), "tracker-module")
  expect_equal(as.character(mod$ModuleName), "AMIGA SUITE TEST")
  expect_equal(nrow(mod$SampleInfo), 31L)
  expect_equal(as.integer(mod$PatternOrderLength), 2L)
  expect_equal(as.integer(mod$PatternOrder)[1:2], c(0L, 1L))
  expect_equal(as.character(mod$TrackerFlag), "M.K.")
  expect_equal(length(mod$Patterns), 2L)
  
  # Each 4-channel pattern has 64 rows * 4 channels = 256 cells
  pat1 <- mod$Patterns[[1]]$Pattern
  expect_s3_class(pat1, "data.frame")
  expect_equal(nrow(pat1), 256L)
  
  # Round-trip write and auto-detected read
  tmp_mod <- tempfile(fileext = ".mod")
  on.exit(unlink(tmp_mod), add = TRUE)
  write_amiga_raw(mod, tmp_mod)
  
  mod_reloaded <- read_amiga_raw(tmp_mod)
  expect_identical(attr(mod_reloaded, "file_type"), "tracker-module")
  expect_equal(as.character(mod_reloaded$ModuleName), "AMIGA SUITE TEST")
  expect_equal(length(mod_reloaded$Patterns), 2L)
})

test_that("new_tracker_module supports multi-channel tracker_flag options", {
  mod8 <- new_tracker_module(name = "OCTACHANNEL", n_patterns = 1L, tracker_flag = "8CHN")
  
  expect_equal(as.character(mod8$TrackerFlag), "8CHN")
  expect_equal(length(mod8$Patterns), 1L)
  # 64 rows * 8 channels = 512 cells
  expect_equal(nrow(mod8$Patterns[[1]]$Pattern), 512L)
  
  mod6 <- new_tracker_module(name = "SIXCHANNEL", n_patterns = 1L, tracker_flag = "6CHN")
  expect_equal(as.character(mod6$TrackerFlag), "6CHN")
  expect_equal(nrow(mod6$Patterns[[1]]$Pattern), 384L)
})

test_that("new_tracker_module creates 15-sample SoundTracker module when tracker_flag is NULL", {
  mod15 <- new_tracker_module(name = "SOUNDTRACKER", n_patterns = 1L, tracker_flag = NULL)
  
  expect_identical(attr(mod15, "file_type"), "tracker-module")
  expect_equal(as.character(mod15$ModuleName), "SOUNDTRACKER")
  expect_equal(nrow(mod15$SampleInfo), 15L)
  expect_equal(length(mod15$Patterns), 1L)
  expect_equal(nrow(mod15$Patterns[[1]]$Pattern), 256L)
})

test_that("new_tracker_module embeds amiga_sample audio and loop metadata", {
  # Create a 100-byte 8-bit PCM sample with loop metadata
  pcm_mat <- matrix(as.integer(round(sin(seq(0, 2 * pi, length.out = 100)) * 120)), ncol = 1L)
  smp <- new_amiga_sample(
    pcm_mat,
    sample_rate = 8287,
    bit_depth = 8L,
    loop = TRUE,
    loop_start = 20L,
    loop_length = 80L,
    volume = 0.75
  )
  
  mod <- new_tracker_module(
    name = "WITH SAMPLE",
    samples = list(lead = smp),
    n_patterns = 1L
  )
  
  info1 <- mod$SampleInfo[1L, ]
  expect_equal(as.character(info1$Name), "lead")
  expect_equal(as.integer(info1$Length), 50L)      # 100 bytes / 2
  expect_equal(as.integer(info1$Volume), 48L)      # 0.75 * 64
  expect_equal(as.integer(info1$Wloopstart), 10L)  # 20 bytes / 2
  expect_equal(as.integer(info1$Wloopend), 40L)    # 80 bytes / 2

  # Verify embedded sample decodes cleanly from mod$Samples[[1]]
  decoded_smp <- mod$Samples[[1]]$Sample
  expect_s3_class(decoded_smp, "amiga_sample")
  expect_equal(nrow(decoded_smp), 100L)
})

test_that("new_tracker_module validates arguments properly", {
  expect_error(
    new_tracker_module(tracker_flag = "INVALID"),
    "should be one of"
  )
  expect_error(
    new_tracker_module(samples = vector("list", 32L)),
    "At most 31 samples"
  )
  expect_error(
    new_tracker_module(samples = vector("list", 16L), tracker_flag = NULL),
    "At most 15 samples"
  )
  expect_error(
    new_tracker_module(n_patterns = 0L),
    "between 1 and 64"
  )
  expect_error(
    new_tracker_module(n_patterns = 2L, pattern_order = c(0L, 5L)),
    "between 0 and"
  )
})
