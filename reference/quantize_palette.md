# Quantize Colors from a Raster or Color Matrix

Generates an optimal Amiga color palette using perceptual Median-Cut
clustering in CIELAB space, snapped to OCS/ECS 12-bit (`0x0RGB`) or AGA
24-bit precision.

## Usage

``` r
quantize_palette(
  x,
  n_colors = 16L,
  color_bits = 12L,
  quantizer = c("median-cut", "kmeans", "ham-kmeans"),
  metric = c("sqrt-rgb", "lab", "rgb"),
  background = "#000000",
  weight_power = 0
)
```

## Arguments

- x:

  A `raster` object
  ([`grDevices::as.raster()`](https://rdrr.io/r/grDevices/as.raster.html))
  or a matrix/vector of R color strings.

- n_colors:

  Integer target number of palette colors (e.g., `4`, `16`, `32`).

- color_bits:

  Hardware color precision: `12L` (OCS/ECS 4-bit/channel, default) or
  `24L` (AGA 8-bit/channel).

- quantizer:

  TODO

- metric:

  Perceptual color distance metric (currently `"lab"` TODO options).

- background:

  Background color used to composite semi-transparent pixels before
  quantization (default `"#000000"`).

- weight_power:

  Frequency weighting exponent in `[0, 1]` for quantization.

## Value

Character vector of hex RGB strings (`"#RRGGBB"`).
