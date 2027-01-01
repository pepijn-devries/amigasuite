# Write an `amiga_raw` Object Back to Disk Losslessly

Write an `amiga_raw` Object Back to Disk Losslessly

## Usage

``` r
write_amiga_raw(x, path)
```

## Arguments

- x:

  An object inheriting from `"amiga_raw"`.

- path:

  Destination file path. It can also be a
  [`adfExplorer::virtual_path()`](https://pepijn-devries.github.io/adfExplorer/reference/virtual_path.html)
  referencing a virtual file.

## Value

Returns `path` invisibly.

## Examples

``` r
mod <- read_amiga_raw(system.file("example-files", "mod.intro", package = "amigasuite"))

tmp <- tempfile(fileext = ".mod")
write_amiga_raw(mod, tmp)
unlink(tmp)
```
