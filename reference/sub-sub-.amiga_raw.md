# Extract and interpret a chunk or field by name or path

Extract and interpret a chunk or field by name or path

## Usage

``` r
# S3 method for class 'amiga_raw'
x[[i, ...]]
```

## Arguments

- x:

  An `"amiga_raw"` object.

- i:

  Character path/field name or integer `node_id`.

- ...:

  Passed to
  [`interpret()`](https://pepijn-devries.github.io/amigasuite/reference/interpret.md).

## Value

Decoded `"amiga_val"`, `data.frame`, or `list`.
