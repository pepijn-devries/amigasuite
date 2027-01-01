# Coerce Objects to an Amiga Animation

Converts a `list` of frames (each an `amiga_bitmap`, `raster`, or colour
matrix), a single `amiga_bitmap`, or an `amiga_iff_animation` into an
`amiga_animation` object.

## Usage

``` r
as_amiga_animation(x, ...)

# S3 method for class 'amiga_animation'
as_amiga_animation(x, ...)

# S3 method for class 'amiga_bitmap'
as_amiga_animation(
  x,
  fps = 50,
  loop = TRUE,
  compression = c("op5", "none"),
  ...
)

# S3 method for class 'list'
as_amiga_animation(
  x,
  fps = 50,
  loop = TRUE,
  compression = c("op5", "none"),
  ...
)

# S3 method for class 'amiga_iff_anim'
as_amiga_animation(
  x,
  fps = NULL,
  video_standard = c("PAL", "NTSC"),
  loop = NULL,
  trim_loop = TRUE,
  ...
)
```

## Arguments

- x:

  Object to coerce (`amiga_animation`, `amiga_bitmap`, `list`, or
  `amiga_iff` with form type `"ANIM"`).

- ...:

  Additional arguments passed to methods (for `list` inputs, forwarded
  to
  [`as_amiga_bitmap()`](https://pepijn-devries.github.io/amigasuite/reference/as_amiga_bitmap.md)
  when coercing non-`amiga_bitmap` frames).

- fps:

  Numeric frame rate in frames per second (default `50` for PAL; use
  `60` for NTSC), or a positive numeric vector with one entry per frame.

- loop:

  Logical indicating whether the animation should loop continuously
  (default `TRUE`).

- compression:

  Character IFF `ANIM` delta-compression operation code stored on the
  object: `"none"` for uncompressed `BODY` frames or `"op5"` (default)
  for vertical byte delta (`DLTA`) encoding.

- video_standard:

  Character vertical blanking standard used to convert `ANHD` `RelTime`
  jiffies to frames per second when `fps` is `NULL`: `"PAL"` (`50` Hz,
  default) or `"NTSC"` (`60` Hz).

- trim_loop:

  Logical; if `TRUE` (default), strips the two trailing loop-bridging
  frames typically appended by Amiga `ANIM` encoders when they duplicate
  the first two frames of the animation cycle.

## Value

An S3 object of class `c("amiga_animation", "list")`.
