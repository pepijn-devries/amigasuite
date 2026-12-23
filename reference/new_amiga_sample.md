# Construct an Amiga audio sample object

Creates an `amiga_sample` object holding signed 8-bit or 16-bit PCM
waveform data (as a 1-column matrix for mono or 2-column matrix for
stereo) along with playback rate, loop points, volume, and compression
metadata.

## Usage

``` r
new_amiga_sample(
  data,
  sample_rate = 8363,
  bit_depth = 8L,
  loop = FALSE,
  loop_start = 0L,
  loop_length = 0L,
  volume = 1,
  compression = c("none", "fibonacci", "exponential")
)
```

## Arguments

- data:

  An integer/numeric vector (mono) or 2-column matrix (stereo) of signed
  PCM sample values (`-128..127` for 8-bit, `-32768..32767` for 16-bit).

- sample_rate:

  Numeric playback frequency in Hz (default `8363`).

- bit_depth:

  Integer bit depth, either `8L` (default) or `16L`.

- loop:

  Logical indicating whether the sample has an active playback loop.

- loop_start:

  Integer 0-based sample offset where the repeat loop begins.

- loop_length:

  Integer number of samples in the repeat loop.

- volume:

  Numeric playback volume in `0..1` (default `1`).

- compression:

  Character compression scheme (`"none"`, `"fibonacci"`, or
  `"exponential"`).

## Value

An object of class `c("amiga_sample", "matrix", "array")`.
