# Convert a Raster or Colour Matrix to an Amiga Bitmap

Convert a Raster or Colour Matrix to an Amiga Bitmap

## Usage

``` r
as_amiga_bitmap(x, ...)

# S3 method for class 'amiga_raw'
as_amiga_bitmap(x, which = 1L, ...)

# S3 method for class 'amiga_workbench_icon'
as_amiga_bitmap(x, which = c("normal", "selected"), ...)

# S3 method for class 'amiga_bitmap'
as_amiga_bitmap(x, ...)

# S3 method for class 'amiga_iff_ilbm'
as_amiga_bitmap(x, ...)

# S3 method for class 'amiga_animation'
as_amiga_bitmap(x, which = 1L, ...)

# S3 method for class 'amiga_iff_anim'
as_amiga_bitmap(x, which = 1L, ...)

# Default S3 method
as_amiga_bitmap(
  x,
  depth = 4L,
  mode = c("indexed", "ehb", "ham6", "ham8", "direct"),
  palette = NULL,
  dither = c("none", "floyd-steinberg", "jjn", "stucki", "atkinson", "burkes", "sierra",
    "two-row-sierra", "sierra-lite"),
  pixel_aspect = 1,
  rescale = FALSE,
  colour_bits = 12L,
  quantiser = c("auto", "median-cut", "kmeans", "ham-kmeans"),
  metric = c("sqrt-rgb", "lab", "rgb"),
  background = "#000000",
  weight_power = 0,
  compression = c("none", "byterun1"),
  ...
)
```

## Arguments

- x:

  Object to convert (`raster`, colour matrix, `amiga_bitmap`, or
  `amiga_iff_ilbm`).

- ...:

  Additional arguments passed to S3 methods.

- which:

  For `amiga_workbench_icon` objects, either `"normal"` (or `1L`,
  default) for the unselected icon image, or `"selected"` (or `2L`) for
  the highlighted/selected state rendered according to the gadget flags
  (`TWO_IMAGE_MODE`, `BACKFILL_MODE`, or colour complement).

- depth:

  Integer bitplane depth (`1`–`8`, or `24` for `"direct"`).

- mode:

  Character display mode: `"indexed"`, `"ehb"`, `"ham6"`, `"ham8"`, or
  `"direct"`.

- palette:

  Optional character vector of hex colours. If `NULL`, an optimal
  palette is generated automatically.

- dither:

  Error-diffusion dithering kernel: `"none"`, `"floyd-steinberg"`,
  `"jjn"`, `"stucki"`, `"atkinson"`, `"burkes"`, `"sierra"`,
  `"two-row-sierra"`, or `"sierra-lite"`.

- pixel_aspect:

  Numeric target pixel height-to-width ratio (default 1.0; e.g., 2.0 for
  Amiga low-res non-interlaced screens).

- rescale:

  Logical; if `TRUE` and `pixel_aspect != 1`, resample rows by
  `1 / pixel_aspect` so the image keeps its visual proportions.

- colour_bits:

  Hardware colour precision: `12L` (OCS/ECS 4-bit/channel, default) or
  `24L` (AGA 8-bit/channel).

- quantiser:

  Character palette quantisation algorithm: `"auto"` (default; selects
  `"ham-kmeans"` for `"ham6"`/`"ham8"` modes and `"median-cut"`
  otherwise),`"median-cut"`, `"kmeans"`, or `"ham-kmeans"`.

- metric:

  Character colour distance metric used during quantisation and
  dithering: "sqrt-rgb"(default),"lab"(CIELAB), or"rgb".

- background:

  Background colour used to composite semi-transparent pixels before
  quantisation (default `"#000000"`).

- weight_power:

  Frequency weighting exponent in `[0, 1]` for quantisation.

- compression:

  Character compression mode stored on the bitmap ("none", default, or
  "byterun1"), or corresponding integer code (0L/1L)

## Value

An `amiga_bitmap` S3 object.

## Examples

``` r
mat <- matrix(c("#000000", "#FF0000", "#00FF00", "#0000FF"), 2, 2)
pal <- quantise_palette(mat, n_colours = 2L)
bmp <- as_amiga_bitmap(mat, depth = 1L, palette = pal)
```
