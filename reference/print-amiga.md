# Print Amiga Objects

Displays concise, human-readable summaries of `amiga_raw`, `amiga_val`,
`amiga_struct_list`, `amiga_animation`, `amiga_bitmap`, `amiga_sample`,
and `amiga_glyphs` objects without cluttering attributes.

## Usage

``` r
# S3 method for class 'amiga_raw'
print(x, tree = FALSE, max_depth = 2L, ...)

# S3 method for class 'amiga_val'
print(x, ...)

# S3 method for class 'amiga_struct_list'
print(x, max_items = 10L, ...)

# S3 method for class 'amiga_animation'
print(x, ...)

# S3 method for class 'amiga_bitmap'
print(x, ...)

# S3 method for class 'amiga_sample'
print(x, ...)

# S3 method for class 'amiga_glyphs'
print(x, ...)
```

## Arguments

- x:

  An `amiga_raw`, `amiga_val`, `amiga_struct_list`, `amiga_animation`,
  `amiga_bitmap`, `amiga_sample`, or `amiga_glyphs` object.

- tree:

  Logical; if `TRUE`, prints an indented structural hierarchy of mapped
  chunks and fields up to `max_depth` (default `FALSE`).

- max_depth:

  Integer maximum tree depth to display when `tree = TRUE` (default
  `2L`).

- ...:

  Additional arguments passed to underlying
  [`base::print()`](https://rdrr.io/r/base/print.html) methods.

- max_items:

  Integer maximum number of list entries to display before truncating
  with a summary count (default `10L`).

## Value

Returns `x` invisibly.

## Examples

``` r
mod <- read_amiga_raw(system.file("example-files", "mod.intro", package = "amigasuite"))
print(mod, tree = TRUE, max_depth = 1L)
#> <amiga_tracker_module / amiga_raw> 9,214 bytes | 293 mapped nodes
#> Source: mod.intro
#> 
#> Structure:
#>   - ModuleName <string_nullpadded> (offset: 0, size: 20 B)
#>   - SampleInfo[1..31] <tracker_sample_info> (offset: 20, total: 930 B)
#>   - PatternOrderLength <uint8> (offset: 950, size: 1 B)
#>   - TrackerByte <raw> (offset: 951, size: 1 B)
#>   - PatternOrder <uint8> (offset: 952, size: 128 B)
#>   - TrackerFlag <string_nullpadded> (offset: 1080, size: 4 B)
#>   - Patterns[1..4] <tracker_patterns> (offset: 1084, total: 4096 B)
#>   - Samples[1..31] <tracker_samples> (offset: 5180, total: 4034 B)
print(mod$ModuleName)
#> <amiga_val:string_nullpadded>
#> [1] "intro"
print(mod$Samples, max_items = 2L)
#> <amiga_struct_list (tracker_samples): 31 entries>
#>   [1] <struct: Sample>
#>   [2] <struct: Sample>
#>   ... and 29 more entries

smp <- new_amiga_sample(c(0L, 64L, 127L, 0L, -128L, -64L))
print(smp)
#> <amiga_sample: 6 frames, 8-bit mono @ 8363 Hz (0.001 s), one-shot, compression=none>
#>   [1:6] 0 64 127 0 -128 -64
```
