# Validate Structural Invariants of an `amiga_raw` Object

Validate Structural Invariants of an `amiga_raw` Object

## Usage

``` r
validate_amiga_raw(x)
```

## Arguments

- x:

  An object inheriting from `"amiga_raw"`.

## Value

Returns `x` invisibly if valid; otherwise throws an informative error.

## Examples

``` r
mod <- read_amiga_raw(system.file("example-files", "mod.intro", package = "amigasuite"))
validate_amiga_raw(mod)
```
