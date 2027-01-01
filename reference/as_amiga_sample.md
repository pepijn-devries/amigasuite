# Coerce Objects to an Amiga Audio Sample

Converts an `amiga_sample`, numeric/integer PCM vector or matrix, IFF
audio container (`amiga_iff_8svx` or `amiga_iff_16sv`), or ProTracker
module (`amiga_tracker_module`) into an `amiga_sample` object.

## Usage

``` r
as_amiga_sample(x, ...)

# S3 method for class 'amiga_sample'
as_amiga_sample(x, ...)

# Default S3 method
as_amiga_sample(x, ...)

# S3 method for class 'amiga_iff_8svx'
as_amiga_sample(x, ...)

# S3 method for class 'amiga_iff_16sv'
as_amiga_sample(x, ...)

# S3 method for class 'amiga_tracker_module'
as_amiga_sample(x, which = NULL, ...)
```

## Arguments

- x:

  Object to convert (`amiga_sample`, numeric/integer vector or
  1-/2-column matrix, `amiga_iff_8svx`, `amiga_iff_16sv`, or
  `amiga_tracker_module`).

- ...:

  Additional arguments passed to S3 methods (such as
  [`new_amiga_sample()`](https://pepijn-devries.github.io/amigasuite/reference/new_amiga_sample.md)
  arguments for the default method).

- which:

  Integer 1-based sample slot index (`1` to `31`) to extract when `x` is
  an `amiga_tracker_module` object. Defaults to `NULL`, which selects
  the first non-empty sample slot (or `1L` if all slots are empty).

## Value

An `amiga_sample` S3 object.

## See also

[`new_amiga_sample()`](https://pepijn-devries.github.io/amigasuite/reference/new_amiga_sample.md),
[`as_iff()`](https://pepijn-devries.github.io/amigasuite/reference/as_iff.md),
[`plot.amiga_raw()`](https://pepijn-devries.github.io/amigasuite/reference/plot-amiga.md)

## Examples

``` r
smp <- as_amiga_sample(c(0L, 64L, 127L, 0L, -128L, -64L), sample_rate = 8363)
mod <- read_amiga_raw(system.file("example-files", "mod.intro", package = "amigasuite"))
mod_smp <- as_amiga_sample(mod)
```
