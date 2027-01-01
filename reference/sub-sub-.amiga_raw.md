# Extract and Interpret a Chunk or Field by Name or Path

Extract and Interpret a Chunk or Field by Name or Path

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

## Examples

``` r
mod <- read_amiga_raw(system.file("example-files", "mod.intro", package = "amigasuite"))
mod[["ModuleName"]]
#> <amiga_val:string_nullpadded>
#> [1] "intro"
```
