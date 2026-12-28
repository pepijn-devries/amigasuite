# Coerce Objects to an Amiga Animation

Converts a `list` of frames (each an amiga_bitmap, `raster`, or color
matrix), a single amiga_bitmap, or an amiga_iff object containing an
`ANIM` form into an `amiga_animation` object.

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
  compression = c("byterun1", "none"),
  ...
)

# S3 method for class 'list'
as_amiga_animation(
  x,
  fps = 50,
  loop = TRUE,
  compression = c("byterun1", "none"),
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

  Numeric frame rate in frames per second. Defaults to `NULL`, which
  infers the frame rate from `ANHD` `RelTime` jiffies (`50 / RelTime`
  under `"PAL"` or `60 / RelTime` under `"NTSC"`, falling back to the
  vblank rate when absent or `0`).

- loop:

  Logical indicating whether playback should loop. Defaults to `NULL`,
  which infers looping from `DPAN` or trailing loop-bridging frames.

- compression:

  Integer IFF `ANIM` compression mode (`"byterun1"` or `"none"`, default
  `"byterun1"`).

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
