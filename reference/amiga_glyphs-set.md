# Write an `amiga_glyphs` Collection Back into a Diskfont Object

Packs the glyph bitmaps horizontally into a 16-bit word-aligned strike
bitmap and updates `CharLoc` and `CharData` (as well as `CharSpace` and
`CharKern` if present) on `x`.

## Usage

``` r
amiga_glyphs(x) <- value
```

## Arguments

- x:

  An `amiga_raw` object with `file_type == "diskfont"`.

- value:

  An `amiga_glyphs` object.

## Value

The updated `amiga_raw` object.
