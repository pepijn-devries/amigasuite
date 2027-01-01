# Slice rectangular sub-regions from an Amiga bitmap

Extracts one or more rectangular sub-bitmaps (such as individual font
glyphs or sprite frames) from an `amiga_bitmap` matrix while preserving
its class, bit depth, palette, and pixel aspect ratio.

## Usage

``` r
slice_amiga_bitmap(
  x,
  x_offset,
  width,
  y_offset = 0L,
  height = nrow(x),
  names = NULL
)
```

## Arguments

- x:

  An `amiga_bitmap` object.

- x_offset:

  Integer vector of 0-based horizontal starting offsets in pixels.

- width:

  Integer vector of slice widths in pixels.

- y_offset:

  Integer vector of 0-based vertical starting offsets in pixels.
  Defaults to `0L`.

- height:

  Integer vector of slice heights in pixels. Defaults to `nrow(x)`.

- names:

  Optional character vector of names assigned to the returned list.

## Value

A `list` of `amiga_bitmap` matrices. bmp \<-
new_amiga_bitmap(matrix(c(0L, 1L, 1L, 0L), 2, 2), depth = 1L)
as.raster(bmp) slices \<- slice_amiga_bitmap(bmp, x_offset = c(0L, 1L),
width = 1L)
