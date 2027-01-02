# Create a New ProTracker or SoundTracker Module

Constructs a blank or pre-populated Amiga ProTracker (31-sample) or
SoundTracker (15-sample) module (`file_type = "tracker-module"`). The
returned `amiga_raw` object contains valid header, pattern order, empty
64-row pattern tables, and sample descriptors ready for in-place editing
or export via
[`write_amiga_raw()`](https://pepijn-devries.github.io/amigasuite/reference/write_amiga_raw.md).

## Usage

``` r
new_tracker_module(
  name = "",
  samples = list(),
  sample_names = NULL,
  n_patterns = 1L,
  pattern_order = NULL,
  tracker_flag = c("M.K.", "M!K!", "FLT4", "FLT8", "2CHN", "4CHN", "6CHN", "8CHN",
    "16CH", "32CH")
)
```

## Arguments

- name:

  Character string giving the module title (truncated or padded with
  null bytes to 20 characters). Defaults to `""`.

- samples:

  Optional list of up to 31 (ProTracker) or 15 (SoundTracker)
  `amiga_sample` objects (or objects coercible via
  [`as_amiga_sample()`](https://pepijn-devries.github.io/amigasuite/reference/as_amiga_sample.md)).
  Unfilled slots are initialised as silent zero-length samples. Defaults
  to [`list()`](https://rdrr.io/r/base/list.html).

- sample_names:

  Optional character vector of sample names matching `samples` (each
  truncated or padded to 22 characters). Defaults to `names(samples)` or
  `""`.

- n_patterns:

  Integer number of 64-row patterns to allocate (between `1L` and
  `64L`). Defaults to `1L`.

- pattern_order:

  Optional integer vector of 0-based pattern indices defining the
  playback song sequence (length `1L` to `128L`). Defaults to
  `seq_len(n_patterns) - 1L`.

- tracker_flag:

  Character string specifying the 4-byte ProTracker or FastTracker
  signature (`"M.K."`, `"M!K!"`, `"FLT4"`, `"FLT8"`, `"2CHN"`, `"4CHN"`,
  `"6CHN"`, `"8CHN"`, `"16CH"`, or `"32CH"`) for 31-sample modules, or
  `NULL` to create a 15-sample SoundTracker module without a signature
  tag. Defaults to `"M.K."`.

## Value

An `amiga_raw` object with `file_type = "tracker-module"`.

## See also

[`as_amiga_sample()`](https://pepijn-devries.github.io/amigasuite/reference/as_amiga_sample.md),
[`read_amiga_raw()`](https://pepijn-devries.github.io/amigasuite/reference/read_amiga_raw.md),
[`write_amiga_raw()`](https://pepijn-devries.github.io/amigasuite/reference/write_amiga_raw.md)

## Examples

``` r
mod <- new_tracker_module(name = "AMIGA SUITE DEMO", n_patterns = 2L)
print(mod)
#> <amiga_tracker_module / amiga_raw> 3,132 bytes | 289 mapped nodes
```
