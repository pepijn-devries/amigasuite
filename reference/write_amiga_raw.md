# Write an amiga_raw object back to disk losslessly

Write an amiga_raw object back to disk losslessly

## Usage

``` r
write_amiga_raw(x, path)
```

## Arguments

- x:

  An `"amiga_raw"` object.

- path:

  Destination file path. It can also be a
  [`adfExplorer::virtual_path()`](https://pepijn-devries.github.io/adfExplorer/reference/virtual_path.html)
  referencing a virtual file.

## Value

Returns `path` invisibly.
