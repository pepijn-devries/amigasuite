# Coerce Amiga Objects to a Raster Object

Converts an `amiga_bitmap`, `amiga_raw`, `amiga_workbench_icon`,
`amiga_animation`, `amiga_iff_anim`, or `amiga_glyphs` object into a
`grDevices` `raster` representation.

## Usage

``` r
# S3 method for class 'amiga_bitmap'
as.raster(x, ...)

# S3 method for class 'amiga_raw'
as.raster(x, ...)

# S3 method for class 'amiga_animation'
as.raster(x, frame = 1L, ...)

# S3 method for class 'amiga_iff_anim'
as.raster(x, frame = 1L, ...)
```

## Arguments

- x:

  An `amiga_bitmap`, `amiga_raw`, `amiga_workbench_icon`,
  `amiga_animation`, `amiga_iff_anim`, or `amiga_glyphs` object.

- ...:

  Additional arguments passed to methods.

- frame:

  Integer 1-based frame index to extract from an animation (default
  `1L`).

## Value

A `raster` object.

## Examples

``` r
mat <- matrix(c("#0055AA", "#FFFFFF", "#000000", "#FF8800"), 2, 2)
bmp <- as_amiga_bitmap(mat, depth = 2L)
rst <- as.raster(bmp)

ilbm <- read_amiga_raw(system.file("example-files", "logo-32colour.iff", package = "amigasuite"))
ilbm_rst <- as.raster(ilbm)

anim <- new_amiga_animation(list(bmp, bmp), fps = 25)
frame1_rst <- as.raster(anim, frame = 1L)
```
