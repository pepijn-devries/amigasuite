# Construct a Tokenized or Protected AmigaBASIC File Object

Tokenizes a character vector of AmigaBASIC source lines into a validated
`amiga_raw` object (`file_type = "amiga-basic"` or
`"amiga-basic-protected"` when `protected = TRUE`).

## Usage

``` r
new_amiga_basic(code = character(0), protected = FALSE)
```

## Arguments

- code:

  Character vector of AmigaBASIC source lines (e.g.
  `c('10 PRINT "HELLO"', '20 END')`). Lines containing embedded newlines
  are automatically split.

- protected:

  Logical; if `TRUE`, encrypts the tokenized payload using the
  AmigaBASIC `SAVE ...,P` stream cipher (`0xF4` header). Defaults to
  `FALSE` (`0xF5` header).

## Value

An `amiga_raw` object of type `"amiga-basic"` or
`"amiga-basic-protected"`.
