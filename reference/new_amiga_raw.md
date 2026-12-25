# Low-level constructor for amiga_raw objects

Low-level constructor for amiga_raw objects

## Usage

``` r
new_amiga_raw(x, chunk_map, file_type = "guess", source_path = NA_character_)
```

## Arguments

- x:

  A `raw` vector containing the untouched file bytes.

- chunk_map:

  A `data.frame` of byte offsets and lengths produced by
  `cpp_map_file()`.

- file_type:

  Character scalar identifying the format (e.g. `"iff"`,
  `"tracker-module"`). TODO default `"guess"`

- source_path:

  Optional character scalar recording the origin file path. It can also
  be a
  [`adfExplorer::virtual_path()`](https://pepijn-devries.github.io/adfExplorer/reference/virtual_path.html)
  referencing a virtual file.

## Value

An S3 object of class `c("amiga_<type>", "amiga_raw")`.
