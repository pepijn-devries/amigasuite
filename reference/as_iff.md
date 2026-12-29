# Convert an Amiga Media Object to an IFF Container

Encodes an amiga_sample, amiga_bitmap, or amiga_animation object into a
validated amiga_raw IFF container (`FORM 8SVX`, `FORM 16SV`,
`FORM ILBM`, or `FORM ANIM`).

## Usage

``` r
as_iff(x, ...)

# S3 method for class 'amiga_sample'
as_iff(x, ...)

# S3 method for class 'amiga_bitmap'
as_iff(
  x,
  compression = c("byterun1", "none"),
  brush = FALSE,
  grab = c(0L, 0L),
  transparent_color = 0L,
  ...
)

# S3 method for class 'amiga_animation'
as_iff(
  x,
  body_compression = c("byterun1", "none"),
  video_standard = c("PAL", "NTSC"),
  ...
)
```

## Arguments

- x:

  Object to convert.

- ...:

  Additional arguments passed to S3 methods.

- compression:

  Integer ILBM compression method (`"byterun1"` RLE, default; `"none"` =
  uncompressed).

- brush:

  Logical; if `TRUE`, formats the `ILBM` as a Deluxe Paint brush with
  `Masking = 2` (`TransparentColor`) and a `GRAB` hotspot chunk instead
  of a full-screen `CAMG` viewport.

- grab:

  Integer vector `c(x, y)` specifying the brush hotspot coordinate
  stored in the `GRAB` chunk when `brush = TRUE` (default `c(0L, 0L)`).

- transparent_color:

  Integer color index treated as transparent when `brush = TRUE`
  (default `0L`).

- body_compression:

  Character ILBM compression method used for Frame 1's initial `BODY`
  (and all frames when animation `compression == "none"`): `"byterun1"`
  (ByteRun1 PackBits RLE, default) or `"none"` (uncompressed).

- video_standard:

  Character vertical blanking standard used to convert `fps` to `ANHD`
  `RelTime` jiffies: `"PAL"` (`50` Hz, default) or `"NTSC"` (`60` Hz).

## Value

An S3 object inheriting from `"amiga_iff"` and `"amiga_raw"`.
