# Plot an `amiga_raw` Object

Attempts to extract and render an embedded `amiga_bitmap` via
[`as_amiga_bitmap()`](https://pepijn-devries.github.io/amigasuite/reference/as_amiga_bitmap.md),
falling back to an embedded `amiga_sample` waveform via
[`as_amiga_sample()`](https://pepijn-devries.github.io/amigasuite/reference/as_amiga_sample.md),
or plotting the raw byte values (`0..255`) by byte offset as a last
resort.

## Usage

``` r
# S3 method for class 'amiga_raw'
plot(x, asp = NULL, interpolate = FALSE, ...)

# S3 method for class 'amiga_bitmap'
plot(x, asp = attr(x, "pixel_aspect") %||% 1, interpolate = FALSE, ...)

# S3 method for class 'amiga_sample'
plot(x, ...)
```

## Arguments

- x:

  An `amiga_raw` object.

- asp:

  Numeric pixel aspect ratio (height-to-width) passed to
  [`graphics::plot.window()`](https://rdrr.io/r/graphics/plot.window.html).
  Defaults to `attr(x, "pixel_aspect")` or `1.0`.

- interpolate:

  Logical; if `TRUE`, applies linear interpolation when rendering the
  raster image via
  [`graphics::rasterImage()`](https://rdrr.io/r/graphics/rasterImage.html).

- ...:

  Additional arguments passed to
  [`as_amiga_bitmap()`](https://pepijn-devries.github.io/amigasuite/reference/as_amiga_bitmap.md),
  [`as_amiga_sample()`](https://pepijn-devries.github.io/amigasuite/reference/as_amiga_sample.md),
  or
  [`graphics::plot.default()`](https://rdrr.io/r/graphics/plot.default.html).

## Value

Returns `x` invisibly.

## Examples

``` r
mat <- matrix(c("#0055AA", "#FFFFFF", "#000000", "#FF8800"), 2, 2)
bmp <- as_amiga_bitmap(mat, depth = 2L)
plot(bmp)


smp <- new_amiga_sample(c(0L, 64L, 127L, 0L, -128L, -64L), sample_rate = 8363)
plot(smp)


mod <- read_amiga_raw(system.file("example-files", "mod.intro", package = "amigasuite"))
plot(mod)
```
