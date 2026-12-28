# Construct an Amiga Animation Object

Low-level constructor that validates a list of uniform amiga_bitmap
frames and attaches animation playback attributes (`fps`, `loop`, and
`compression`).

## Usage

``` r
new_amiga_animation(
  frames,
  fps = 50,
  loop = TRUE,
  compression = c("byterun1", "none")
)

# S3 method for class 'amiga_animation'
x[i]

# S3 method for class 'amiga_animation'
c(...)

# S3 method for class 'amiga_animation'
print(x, ...)
```

## Arguments

- frames:

  A non-empty `list` of amiga_bitmap objects sharing identical
  dimensions (`nrow`, `ncol`), `depth`, and `mode`.

- fps:

  Numeric frame rate in frames per second (default `50` for PAL; use
  `60` for NTSC), or a positive numeric vector with one entry per frame.

- loop:

  Logical indicating whether the animation should loop continuously
  (default `TRUE`).

- compression:

  Integer IFF `ANIM` delta-compression operation code stored on the
  object: `"none"` for uncompressed `BODY` frames or `"byterun1"`
  (default) for vertical byte delta (`DLTA`) encoding.

- x:

  An amiga_animation object.

- i:

  Integer, logical, or character index specifying frames to extract.

- ...:

  amiga_animation, amiga_bitmap, or `raster` objects to concatenate (for
  `c.amiga_animation`), or additional arguments passed to or from other
  methods (for `print.amiga_animation`).

## Value

An S3 object of class `c("amiga_animation", "list")`.

## See also

[`as_amiga_animation()`](https://pepijn-devries.github.io/amigasuite/reference/as_amiga_animation.md),
[`as_amiga_bitmap()`](https://pepijn-devries.github.io/amigasuite/reference/as_amiga_bitmap.md),
[`as_iff()`](https://pepijn-devries.github.io/amigasuite/reference/as_iff.md)
