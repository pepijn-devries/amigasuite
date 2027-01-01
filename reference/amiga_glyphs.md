# Extract or Construct an Amiga Diskfont Glyph Collection

Slices the glyph strike bitmap (`CharData`) of a `diskfont` `amiga_raw`
object into an `amiga_glyphs` collection indexed by integer position or
single character.

## Usage

``` r
amiga_glyphs(x, lo_char = NULL, hi_char = NULL)

# S3 method for class 'amiga_glyphs'
x[i]

# S3 method for class 'amiga_glyphs'
x[[i]]

# S3 method for class 'amiga_glyphs'
x$name

# S3 method for class 'amiga_glyphs'
x[[i]] <- value

# S3 method for class 'amiga_glyphs'
x$name <- value

# S3 method for class 'amiga_glyphs'
x[i] <- value
```

## Arguments

- x:

  An `amiga_raw` object with `file_type == "diskfont"`, or a named
  `list` of 1-bit `amiga_bitmap` matrices.

- lo_char:

  Optional integer ASCII code of the first glyph (inferred from
  `x$tf_LoChar` when `x` is an `amiga_raw`). Defaults to `32L`.

- hi_char:

  Optional integer ASCII code of the last glyph (inferred from
  `x$tf_HiChar` when `x` is an `amiga_raw`). When x is a list, hi
  defaults to lo + length(x) - 2L (assuming the last element is .notdef)

- i:

  Integer, logical, or character index specifying glyph(s) to extract or
  replace.

- name:

  Character name of a single glyph to extract or replace.

- value:

  Replacement 1-bit `amiga_bitmap` (or `list` of `amiga_bitmap` objects
  for `[<-`).

## Value

An object of class `amiga_glyphs`.
