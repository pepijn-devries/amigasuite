# Quantise Colours from a Raster or Colour Matrix

Generates an optimal Amiga colour palette using Median-Cut or k-means
clustering, snapped to OCS/ECS 12-bit (0x0RGB) or AGA 24-bit precision.

## Usage

``` r
quantise_palette(
  x,
  n_colours = 16L,
  colour_bits = 12L,
  quantiser = c("median-cut", "kmeans", "ham-kmeans"),
  metric = c("sqrt-rgb", "lab", "rgb"),
  background = "#000000",
  weight_power = 0
)
```

## Arguments

- x:

  A `raster` object
  ([`grDevices::as.raster()`](https://rdrr.io/r/grDevices/as.raster.html))
  or a matrix/vector of R colour strings.

- n_colours:

  Integer target number of palette colours (e.g., `4`, `16`, `32`).

- colour_bits:

  Hardware colour precision: `12L` (OCS/ECS 4-bit/channel, default) or
  `24L` (AGA 8-bit/channel).

- quantiser:

  Character palette quantisation algorithm: `"median-cut"` (default),
  `"kmeans"`, or `"ham-kmeans"`.

- metric:

  Character colour distance metric used during quantisation and
  dithering: "sqrt-rgb"(default),"lab"(CIELAB), or"rgb".

- background:

  Background colour used to composite semi-transparent pixels before
  quantisation (default `"#000000"`).

- weight_power:

  Frequency weighting exponent in `[0, 1]` for quantisation.

## Value

Character vector of hex RGB strings (`"#RRGGBB"`).

## Examples

``` r
mat <- matrix(c("#000000", "#FF0000", "#00FF00", "#0000FF"), 2, 2)
pal <- quantise_palette(mat, n_colours = 2L)
```
