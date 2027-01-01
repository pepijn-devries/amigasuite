# Construct a Tokenised or Protected AmigaBASIC File Object

Tokenises a character vector of AmigaBASIC source lines into a validated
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
  are automatically split. Lines containing only blanks/whitespaces are
  stripped.

- protected:

  Logical; if `TRUE`, encrypts the tokenised payload using the
  AmigaBASIC `SAVE ...,P` stream cipher (`0xF4` header). Defaults to
  `FALSE` (`0xF5` header).

## Value

An `amiga_raw` object of type `"amiga-basic"` or
`"amiga-basic-protected"`.

## See also

[`new_amiga_raw()`](https://pepijn-devries.github.io/amigasuite/reference/new_amiga_raw.md),
[`read_amiga_raw()`](https://pepijn-devries.github.io/amigasuite/reference/read_amiga_raw.md),
[`write_amiga_raw()`](https://pepijn-devries.github.io/amigasuite/reference/write_amiga_raw.md)

## Examples

``` r
bas <- new_amiga_basic(c('10 PRINT "HELLO"', '20 END'))
bas$Lines$Tokens
#> [1] "10 PRINT \"HELLO\"" "20 END"            
#> attr(,"amiga_type")
#> [1] "amiga_basic_tokens"

prot <- new_amiga_basic(c('10 x = 42 : PRINT x', '20 END'), protected = TRUE)
prot$ProtectedData$Lines$Tokens
#> [1] "10 x = 42 : PRINT x" "20 END"             
#> attr(,"amiga_type")
#> [1] "amiga_basic_tokens"
```
