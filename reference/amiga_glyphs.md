# Extract or construct an Amiga diskfont glyph collection

Slices the glyph strike bitmap (`CharData`) of a `diskfont` `amiga_raw`
object into an `amiga_glyphs` collection indexed by integer position or
single character.

## Usage

``` r
amiga_glyphs(x, lo_char = NULL, hi_char = NULL)
```

## Arguments

- x:

  An `amiga_raw` object with `file_type == "diskfont"`, or a named
  `list` of 1-bit `amiga_bitmap` matrices.

- lo_char:

  Optional integer ASCII code of the first glyph (inferred from
  `x$tf_LoChar` when `x` is an `amiga_raw`).

- hi_char:

  Optional integer ASCII code of the last glyph (inferred from
  `x$tf_HiChar` when `x` is an `amiga_raw`).

## Value

An object of class `amiga_glyphs`.
