# Extract and Interpret a Chunk or Field Using `$`

Extract and Interpret a Chunk or Field Using `$`

## Usage

``` r
# S3 method for class 'amiga_raw'
x$name
```

## Arguments

- x:

  An `"amiga_raw"` object.

- name:

  Field or chunk name.

## Value

Decoded `"amiga_val"`, `data.frame`, or `list`.

## Examples

``` r
mod <- read_amiga_raw(system.file("example-files", "mod.intro", package = "amigasuite"))
mod$PatternOrderLength
#> <amiga_val:uint8>
#> [1] 9
```
