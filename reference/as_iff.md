# Convert an Amiga Media Object to an IFF Container

Encodes an `amiga_sample`, `amiga_bitmap`, or `amiga_animation` object
into a validated `amiga_raw` IFF container (`FORM 8SVX`, `FORM 16SV`,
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
  transparent_colour = 0L,
  ...
)

# S3 method for class 'amiga_animation'
as_iff(
  x,
  body_compression = c("byterun1", "none"),
  video_standard = c("PAL", "NTSC"),
  ...
)

# S3 method for class 'character'
as_iff(
  x,
  chunk_type = c("CHRS", "NAME", "AUTH", "(c) ", "ANNO"),
  form_type = "FTXT",
  collapse = FALSE,
  ...
)
```

## Arguments

- x:

  Object to convert.

- ...:

  Additional arguments passed to S3 methods.

- compression:

  Character ILBM compression method (`"byterun1"` RLE, default; `"none"`
  = uncompressed).

- brush:

  Logical; if `TRUE`, formats the `ILBM` as a Deluxe Paint brush with
  `Masking = 2` (`TransparentColor`) and a `GRAB` hotspot chunk instead
  of a full-screen `CAMG` viewport.

- grab:

  Integer vector `c(x, y)` specifying the brush hotspot coordinate
  stored in the `GRAB` chunk when `brush = TRUE` (default `c(0L, 0L)`).

- transparent_colour:

  Integer colour index treated as transparent when `brush = TRUE`
  (default `0L`).

- body_compression:

  Character ILBM compression method used for Frame 1's initial `BODY`
  (and all frames when animation `compression == "none"`): `"byterun1"`
  (ByteRun1 PackBits RLE, default) or `"none"` (uncompressed).

- video_standard:

  Character vertical blanking standard used to convert `ANHD` `RelTime`
  jiffies to frames per second when `fps` is `NULL`: `"PAL"` (`50` Hz,
  default) or `"NTSC"` (`60` Hz).

- chunk_type:

  Character string specifying the 4-character IFF text chunk identifier
  when `x` is a character vector: one of `"CHRS"` (default, character
  stream inside `FORM FTXT`), `"NAME"` (work/document title), `"AUTH"`
  (author name), `"(c) "` (copyright notice), or `"ANNO"`
  (annotation/comment). Multiple elements in `x` are written as
  sequential chunks of `chunk_type` (or joined with newlines when
  `collapse = TRUE`).

- form_type:

  Character string specifying a valid 4-character IFF `FORM` subtype
  registered in `.lookup_lib` (`FormType`, such as `"FTXT"`, `"ILBM"`,
  `"8SVX"`, `"16SV"`, `"ANIM"`, `"SMUS"`, or `"PREF"`). Defaults to
  `"FTXT"` (Amiga IFF Formatted Text).

- collapse:

  Logical; if `TRUE` and `length(x) > 1L`, collapses `x` into a single
  chunk separated by `"\n"` rather than emitting one chunk per element.
  Defaults to `FALSE`.

## Value

An S3 object inheriting from `"amiga_iff"` and `"amiga_raw"`.

## Examples

``` r
mat <- matrix(c("#000000", "#FFFFFF"), 2, 2)
bmp <- as_amiga_bitmap(mat, depth = 1L)
ilbm <- as_iff(bmp)
anim <- new_amiga_animation(list(bmp, bmp), fps = 25)
anim_iff <- as_iff(anim)
```
