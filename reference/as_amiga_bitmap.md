# Coerce Objects to an Amiga Bitmap

Coerce Objects to an Amiga Bitmap

Convert a Raster or Color Matrix to an Amiga Bitmap

## Usage

``` r
as_amiga_bitmap(x, ...)

# S3 method for class 'amiga_bitmap'
as_amiga_bitmap(x, ...)

# S3 method for class 'amiga_iff_ilbm'
as_amiga_bitmap(x, ...)

# Default S3 method
as_amiga_bitmap(
  x,
  depth = 4L,
  mode = c("indexed", "ehb", "ham6", "ham8", "direct"),
  palette = NULL,
  dither = c("none", "floyd-steinberg", "jjn", "stucki", "atkinson", "burkes", "sierra",
    "two-row-sierra", "sierra-lite"),
  color_bits = 12L,
  background = "#000000",
  pixel_aspect = 1,
  rescale = FALSE,
  quantizer = c("auto", "median-cut", "kmeans", "ham-kmeans"),
  metric = c("sqrt-rgb", "lab", "rgb"),
  weight_power = 0,
  compression = c("none", "byterun1"),
  ...
)
```

## Arguments

- x:

  A `raster` object
  ([`grDevices::as.raster()`](https://rdrr.io/r/grDevices/as.raster.html))
  or matrix of R color strings.

- ...:

  Additional arguments passed to S3 methods.

- depth:

  Integer bitplane depth (`1`–`8`, or `24` for `"direct"`).

- mode:

  Character display mode: `"indexed"`, `"ehb"`, `"ham6"`, `"ham8"`, or
  `"direct"`.

- palette:

  Optional character vector of hex colors. If `NULL`, an optimal palette
  is generated automatically.

- dither:

  Error-diffusion dithering kernel: `"none"`, `"floyd-steinberg"`,
  `"jjn"`, `"stucki"`, `"atkinson"`, `"burkes"`, `"sierra"`,
  `"two-row-sierra"`, or `"sierra-lite"`.

- color_bits:

  Hardware color precision (`12L` or `24L`).

- background:

  Background color used to flatten semi-transparent pixels.

- pixel_aspect:

  Target pixel height-to-width ratio (default `1.0`).

- rescale:

  Logical; if `TRUE` and `pixel_aspect != 1`, resample rows by
  `1 / pixel_aspect` so the image keeps its visual proportions.

- quantizer:

  TODO.

- metric:

  Perceptual color distance metric (default `"lab"` TODO options).

- weight_power:

  Frequency weighting exponent in `[0, 1]` for quantization.

- compression:

  Character compression flag stored on the bitmap (`"none"` or
  `"byterun1"`).

## Value

An `amiga_bitmap` S3 object.

An `amiga_bitmap` S3 object.
