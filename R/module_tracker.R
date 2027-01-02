#' Create a New ProTracker or SoundTracker Module
#'
#' Constructs a blank or pre-populated Amiga ProTracker (31-sample) or
#' SoundTracker (15-sample) module (`file_type = "tracker-module"`). The
#' returned `amiga_raw` object contains valid header, pattern order, empty
#' 64-row pattern tables, and sample descriptors ready for in-place editing
#' or export via [write_amiga_raw()].
#'
#' @param name Character string giving the module title (truncated or padded
#'   with null bytes to 20 characters). Defaults to `""`.
#' @param samples Optional list of up to 31 (ProTracker) or 15 (SoundTracker)
#'   `amiga_sample` objects (or objects coercible via [as_amiga_sample()]).
#'   Unfilled slots are initialised as silent zero-length samples. Defaults to
#'   `list()`.
#' @param sample_names Optional character vector of sample names matching
#'   `samples` (each truncated or padded to 22 characters). Defaults to
#'   `names(samples)` or `""`.
#' @param n_patterns Integer number of 64-row patterns to allocate (between
#'   `1L` and `64L`). Defaults to `1L`.
#' @param pattern_order Optional integer vector of 0-based pattern indices
#'   defining the playback song sequence (length `1L` to `128L`). Defaults to
#'   `seq_len(n_patterns) - 1L`.
#' @param tracker_flag Character string specifying the 4-byte ProTracker or
#'   FastTracker signature (`"M.K."`, `"M!K!"`, `"FLT4"`, `"FLT8"`, `"2CHN"`,
#'   `"4CHN"`, `"6CHN"`, `"8CHN"`, `"16CH"`, or `"32CH"`) for 31-sample
#'   modules, or `NULL` to create a 15-sample SoundTracker module without a
#'   signature tag. Defaults to `"M.K."`.
#'
#' @returns An `amiga_raw` object with `file_type = "tracker-module"`.
#' @seealso [as_amiga_sample()], [read_amiga_raw()], [write_amiga_raw()]
#' @examples
#' mod <- new_tracker_module(name = "AMIGA SUITE DEMO", n_patterns = 2L)
#' print(mod)
#'
#' @export
new_tracker_module <- function(name = "",
                               samples = list(),
                               sample_names = NULL,
                               n_patterns = 1L,
                               pattern_order = NULL,
                               tracker_flag = c(
                                 "M.K.", "M!K!", "FLT4", "FLT8",
                                 "2CHN", "4CHN", "6CHN", "8CHN",
                                 "16CH", "32CH"
                               )) {
  has_flag <- !is.null(tracker_flag)
  if (has_flag) {
    tracker_flag <- match.arg(tracker_flag)
  }
  max_samples <- if (has_flag) 31L else 15L
  
  if (length(samples) > max_samples) {
    stop(
      sprintf(
        "At most %d samples are supported when tracker_flag is %s.",
        max_samples, if (has_flag) paste0("'", tracker_flag, "'") else "NULL"
      ),
      call. = FALSE
    )
  }
  
  n_patterns <- as.integer(n_patterns)
  if (length(n_patterns) != 1L || is.na(n_patterns) || n_patterns < 1L || n_patterns > 64L) {
    stop("`n_patterns` must be a single integer between 1 and 64.", call. = FALSE)
  }
  
  # Map validated tracker_flag to channel count (default 4 channels)
  channel_map <- c(
    "M.K." = 4L, "M!K!" = 4L, "FLT4" = 4L, "4CHN" = 4L,
    "2CHN" = 2L, "6CHN" = 6L, "FLT8" = 8L, "8CHN" = 8L,
    "16CH" = 16L, "32CH" = 32L
  )
  n_channels <- if (has_flag) unname(channel_map[tracker_flag]) else 4L
  
  if (is.null(pattern_order)) {
    pattern_order <- seq.int(0L, n_patterns - 1L)
  } else {
    pattern_order <- as.integer(pattern_order)
    if (length(pattern_order) < 1L || length(pattern_order) > 128L) {
      stop("`pattern_order` must have length between 1 and 128.", call. = FALSE)
    }
    if (any(is.na(pattern_order) | pattern_order < 0L | pattern_order >= n_patterns)) {
      stop("`pattern_order` values must be between 0 and `n_patterns - 1`.", call. = FALSE)
    }
  }
  
  order_len <- length(pattern_order)
  order_padded <- c(pattern_order, rep(0L, 128L - order_len))
  
  if (is.null(sample_names)) {
    sample_names <- names(samples) %||% rep("", length(samples))
  }
  sample_names <- c(as.character(sample_names), rep("", max_samples - length(sample_names)))[seq_len(max_samples)]
  
  header_raw <- cpp_encode_chunk(as.character(name)[1L], "string_nullpadded", 20, context = NULL)
  
  sample_info_raw <- raw(0L)
  sample_data_raw <- raw(0L)
  
  for (i in seq_len(max_samples)) {
    if (i <= length(samples) && !is.null(samples[[i]])) {
      smp <- if (inherits(samples[[i]], "amiga_sample")) {
        samples[[i]]
      } else {
        as_amiga_sample(samples[[i]], bit_depth = 8L)
      }
      pcm_bytes <- cpp_encode_chunk(smp, "amiga_sample", NA_real_, context = list(bits = 8L))
      n_bytes <- length(pcm_bytes)
      if (n_bytes %% 2L != 0L) {
        pcm_bytes <- c(pcm_bytes, as.raw(0x00))
        n_bytes <- n_bytes + 1L
      }
      w_len <- as.integer(n_bytes %/% 2L)
      vol <- as.integer(round((attr(smp, "volume") %||% 1.0) * 64))
      vol <- max(0L, min(64L, vol))
      
      has_loop <- isTRUE(attr(smp, "loop"))
      w_loop_start <- if (has_loop) as.integer((attr(smp, "loop_start") %||% 0L) %/% 2L) else 0L
      w_loop_end <- if (has_loop) as.integer((attr(smp, "loop_length") %||% 2L) %/% 2L) else 1L
      
      sample_data_raw <- c(sample_data_raw, pcm_bytes)
    } else {
      w_len <- 0L
      vol <- 64L
      w_loop_start <- 0L
      w_loop_end <- 1L
    }
    
    slot_raw <- c(
      cpp_encode_chunk(sample_names[i], "string_nullpadded", 22, context = NULL),
      cpp_encode_chunk(w_len, "uint16", 2, context = NULL),
      cpp_encode_chunk(0L, "int8", 1, context = NULL),
      cpp_encode_chunk(vol, "uint8", 1, context = NULL),
      cpp_encode_chunk(w_loop_start, "uint16", 2, context = NULL),
      cpp_encode_chunk(w_loop_end, "uint16", 2, context = NULL)
    )
    sample_info_raw <- c(sample_info_raw, slot_raw)
  }
  
  song_meta_raw <- c(
    cpp_encode_chunk(order_len, "uint8", 1, context = NULL),
    as.raw(0x7F),
    cpp_encode_chunk(order_padded, "uint8", 128, context = NULL)
  )
  
  flag_raw <- if (has_flag) {
    cpp_encode_chunk(tracker_flag, "string_nullpadded", 4, context = NULL)
  } else {
    raw(0L)
  }
  
  patterns_raw <- raw(n_patterns * 64L * n_channels * 4L)
  
  full_raw <- c(
    header_raw,
    sample_info_raw,
    song_meta_raw,
    flag_raw,
    patterns_raw,
    sample_data_raw
  )
  
  new_amiga_raw(full_raw, file_type = "tracker-module")
}
