# Coerce an Object to an AmigaBASIC Shape

Converts an `amiga_bitmap` (or any object coercible via
[`as_amiga_bitmap()`](https://pepijn-devries.github.io/amigasuite/reference/as_amiga_bitmap.md),
such as a matrix or `raster`) into a binary AmigaBASIC object file
(`file_type = "amiga-basic-shape"`). AmigaBASIC shapes store either a
hardware Virtual Sprite (`"vsprite"`) or a Blitter Object (`"bob"`) for
use with the AmigaBASIC `OBJECT.SHAPE` statement.

## Usage

``` r
as_amiga_basic_shape(x, ...)

# Default S3 method
as_amiga_basic_shape(
  x,
  type = c("bob", "vsprite"),
  overlay = FALSE,
  save_back = TRUE,
  plane_pick = NULL,
  plane_on_off = NULL,
  palette = NULL,
  ...
)

# S3 method for class 'amiga_bitmap'
as_amiga_basic_shape(
  x,
  type = c("bob", "vsprite"),
  overlay = FALSE,
  save_back = TRUE,
  plane_pick = NULL,
  plane_on_off = NULL,
  palette = NULL,
  ...
)
```

## Arguments

- x:

  An `amiga_bitmap` object, or an object coercible via
  [`as_amiga_bitmap()`](https://pepijn-devries.github.io/amigasuite/reference/as_amiga_bitmap.md).

- ...:

  Additional arguments passed to
  [`as_amiga_bitmap()`](https://pepijn-devries.github.io/amigasuite/reference/as_amiga_bitmap.md)
  when `x` is not already an `amiga_bitmap`.

- type:

  Character string specifying the AmigaBASIC shape type: either `"bob"`
  (Blitter Object, default) or `"vsprite"` (hardware Virtual Sprite).
  Hardware VSprites must have a width of 16 pixels and a depth of 2 or 4
  bitplanes.

- overlay:

  Logical value indicating whether the shape is drawn in overlay mode
  (`0x0008` flag bit). Defaults to `FALSE`.

- save_back:

  Logical value indicating whether the background behind the shape
  should be preserved (`0x0010` flag bit). Defaults to `TRUE`.

- plane_pick:

  Optional integer bitmask specifying which bitplanes receive bitmap
  data. Defaults to `NULL`, which uses the `plane_pick` attribute of `x`
  if non-zero, or `(2^depth) - 1` otherwise.

- plane_on_off:

  Optional integer bitmask specifying the default state of bitplanes
  excluded by `plane_pick`. Defaults to `NULL`, which uses the
  `plane_on_off` attribute of `x` or `0L`.

- palette:

  Optional character vector of RGB4 hex colours (for example,
  `c("#000000", "#FF0000", "#00FF00", "#0000FF")`) used when
  `type = "vsprite"`. Defaults to `NULL`, which extracts the palette
  from `x` or generates a default greyscale palette of length `2^depth`.

## Value

An `amiga_raw` object with `file_type = "amiga-basic-shape"`.

## See also

[`as_amiga_bitmap()`](https://pepijn-devries.github.io/amigasuite/reference/as_amiga_bitmap.md),
[`read_amiga_raw()`](https://pepijn-devries.github.io/amigasuite/reference/read_amiga_raw.md),
[`write_amiga_raw()`](https://pepijn-devries.github.io/amigasuite/reference/write_amiga_raw.md)

## Examples

``` r
mat <- matrix(c(
  "#000000", "#888888", "#888888", "#000000",
  "#888888", "#FFFFFF", "#FFFFFF", "#888888",
  "#888888", "#FFFFFF", "#FFFFFF", "#888888",
  "#000000", "#888888", "#888888", "#000000"
), nrow = 4, ncol = 4, byrow = TRUE)

bmp <- as_amiga_bitmap(mat, depth = 2L)
bob <- as_amiga_basic_shape(bmp, type = "bob")
print(bob)
#> <amiga_amiga_basic_shape / amiga_raw> 42 bytes | 10 mapped nodes
```
