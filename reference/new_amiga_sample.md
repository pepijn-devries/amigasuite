# Construct an Amiga Audio Sample Object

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

# S3 method for class 'amiga_sample'
summary(object, ...)
```

## Arguments

- data:

  An integer/numeric vector (mono) or a 1- or 2-column matrix
  (mono/stereo) of signed PCM sample values (`-128..127` for 8-bit,
  `-32768..32767` for 16-bit).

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

- object:

  An `amiga_sample` object

- ...:

  Ignored

## Value

An object of class `c("amiga_sample", "matrix", "array")`.

## See also

[`as_iff()`](https://pepijn-devries.github.io/amigasuite/reference/as_iff.md),
[`read_amiga_raw()`](https://pepijn-devries.github.io/amigasuite/reference/read_amiga_raw.md)

## Examples

``` r
smp <- new_amiga_sample(c(0L, 64L, 127L, 0L, -128L, -64L), sample_rate = 8363)
summary(smp)
#> $frames
#> [1] 6
#> 
#> $channels
#> [1] 1
#> 
#> $bit_depth
#> [1] 8
#> 
#> $sample_rate
#> [1] 8363
#> 
#> $duration_s
#> [1] 0.0007174459
#> 
#> $loop
#> [1] FALSE
#> 
#> $loop_start
#> [1] 0
#> 
#> $loop_length
#> [1] 0
#> 
#> $volume
#> [1] 1
#> 
#> $compression
#> [1] "none"
#> 
#> $range
#> [1] -128  127
#> 
```
