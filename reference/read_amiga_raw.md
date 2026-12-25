# Read a classic Commodore Amiga file into an indexed raw object

Read a classic Commodore Amiga file into an indexed raw object

## Usage

``` r
read_amiga_raw(path, file_type = "guess")
```

## Arguments

- path:

  Path to the binary file. It can also be a
  [`adfExplorer::virtual_path()`](https://pepijn-devries.github.io/adfExplorer/reference/virtual_path.html)
  referencing a virtual file.

- file_type:

  Format identifier matching `.format_lib` (e.g., `"iff"`,
  `"tracker-module"`, `"system-configuration"`, `"font-contents"`,
  `"diskfont"`). TODO default `"guess"`

## Value

A validated S3 object inheriting from `"amiga_raw"`.
