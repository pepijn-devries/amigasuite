# Read a Classic Commodore Amiga File into an Indexed `raw` Object

Read a Classic Commodore Amiga File into an Indexed `raw` Object

## Usage

``` r
read_amiga_raw(path, file_type = "guess")
```

## Arguments

- path:

  Path to the binary file. It can also be a
  [`adfExplorer::virtual_path()`](https://pepijn-devries.github.io/adfExplorer/reference/virtual_path.html)
  or
  [`adfExplorer::adf_file_con()`](https://pepijn-devries.github.io/adfExplorer/reference/adf_file_con.html)
  referencing a virtual file.

- file_type:

  Character scalar identifying the format (e.g., `"iff"`,
  `"tracker-module"`, `"amiga-basic"`, `"amiga-basic-protected"`), or
  `"guess"` (default) to detect the format automatically via magic
  bytes.

## Value

A validated S3 object inheriting from `"amiga_raw"`.

## Examples

``` r
mod <- read_amiga_raw(system.file("example-files", "mod.intro", package = "amigasuite"))
```
