# Validate Structural Invariants of an Amiga Animation Object

Checks that `x` inherits from `"amiga_animation"`, contains at least one
`amiga_bitmap` frame, and that all frames share identical dimensions,
bit depth, display mode, and (for non-direct modes) colour palettes,
along with valid playback attributes (`fps`, `loop`, and `compression`).

## Usage

``` r
validate_amiga_animation(x, check_palette = TRUE)
```

## Arguments

- x:

  An object inheriting from `"amiga_animation"`.

- check_palette:

  Logical; if `TRUE` (default), requires all non-direct frames to share
  an identical `palette` attribute.

## Value

Returns `x` invisibly if valid; otherwise throws an informative error.

## Examples

``` r
f1 <- as_amiga_bitmap(matrix(c("#000000", "#FFFFFF"), 2, 2))
f2 <- as_amiga_bitmap(matrix(c("#FFFFFF", "#000000"), 2, 2))
anim <- new_amiga_animation(list(f1, f2), fps = 25)
anim2 <- c(anim, f1)
validate_amiga_animation(anim2[1:2])
```
