# Create a New Blank Amiga Bitmap Diskfont

Constructs a valid Amiga loadable hunk executable font
(`file_type = "diskfont"`) initialised with blank glyphs across
`lo_char..hi_char` (plus the trailing `.notdef` fallback glyph).
Individual character bitmaps can then be extracted and replaced using
[`amiga_glyphs()`](https://pepijn-devries.github.io/amigasuite/reference/amiga_glyphs.md)
and
[`amiga_glyphs<-()`](https://pepijn-devries.github.io/amigasuite/reference/amiga_glyphs-set.md).

## Usage

``` r
new_diskfont(
  name = "custom",
  x_size = 8L,
  y_size = 8L,
  baseline = max(0L, as.integer(y_size) - 2L),
  lo_char = 32L,
  hi_char = 126L,
  proportional = FALSE,
  bold_smear = 1L,
  glyphs = NULL,
  ...
)
```

## Arguments

- name:

  Character string specifying the font name (truncated or padded to 31
  characters). Defaults to `"custom"`.

- x_size:

  Integer nominal character width in pixels. Defaults to `8L`.

- y_size:

  Integer character height in pixels. Defaults to `8L`.

- baseline:

  Integer distance in pixels from the top of the character cell to the
  baseline (`0 <= baseline < y_size`). Defaults to
  `max(0L, y_size - 2L)`.

- lo_char:

  Integer ASCII/ISO-8859-1 code of the first defined glyph (`0..255`).
  Defaults to `32L` (space).

- hi_char:

  Integer ASCII/ISO-8859-1 code of the last defined glyph
  (`lo_char..255`). Defaults to `126L` (`"~"`).

- proportional:

  Logical; if `TRUE`, sets the `PROPORTIONAL` flag (`0x0020`) and
  allocates `CharSpace` and `CharKern` tables alongside `CharLoc`.
  Defaults to `FALSE` (fixed-width font).

- bold_smear:

  Integer pixel smear distance used for algorithmic bolding. Defaults to
  `1L`.

- glyphs:

  Optional named list of 1-bit `amiga_bitmap` objects (or matrices
  coercible via
  [`as_amiga_bitmap()`](https://pepijn-devries.github.io/amigasuite/reference/as_amiga_bitmap.md))
  used to populate specific characters immediately upon creation. List
  names must match characters within `lo_char..hi_char` (or
  `".notdef"`), and each glyph must have height `y_size`. Defaults to
  `NULL` (all glyphs initialised as blank).

- ...:

  Ignored.

## Value

An `amiga_raw` object with `file_type = "diskfont"`.

## See also

[`amiga_glyphs()`](https://pepijn-devries.github.io/amigasuite/reference/amiga_glyphs.md),
[`amiga_glyphs<-()`](https://pepijn-devries.github.io/amigasuite/reference/amiga_glyphs-set.md),
[`read_amiga_raw()`](https://pepijn-devries.github.io/amigasuite/reference/read_amiga_raw.md),
[`write_amiga_raw()`](https://pepijn-devries.github.io/amigasuite/reference/write_amiga_raw.md)

## Examples

``` r
# Create a blank 8x8 bitmap font
fnt <- new_diskfont(name = "myfont", x_size = 8L, y_size = 8L)

# Draw an 8x8 'A' glyph from scratch as a 1-bit amiga_bitmap
mat_a <- matrix("#000000", nrow = 8L, ncol = 8L)
mat_a[2L, 4:5] <- "#FFFFFF"
mat_a[3L, c(3L, 6L)] <- "#FFFFFF"
mat_a[4L, c(2L, 7L)] <- "#FFFFFF"
mat_a[5L, 2:7] <- "#FFFFFF"
mat_a[6:7, c(2L, 7L)] <- "#FFFFFF"
bmp_a <- as_amiga_bitmap(mat_a, depth = 1L)

# Replace the 'A' glyph in the font and plot it
glyphs <- amiga_glyphs(fnt)
glyphs[["A"]] <- bmp_a
amiga_glyphs(fnt) <- glyphs
plot(amiga_glyphs(fnt)[["A"]])
```
