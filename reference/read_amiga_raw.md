# Read a classic Commodore Amiga file into an indexed raw object

Read a classic Commodore Amiga file into an indexed raw object

## Usage

``` r
read_amiga_raw(path, file_type)
```

## Arguments

- path:

  Path to the binary file.

- file_type:

  Format identifier matching `.format_lib` (e.g., `"iff"`,
  `"tracker-module"`, `"system-configuration"`, `"font-contents"`,
  `"diskfont"`).

## Value

A validated S3 object inheriting from `"amiga_raw"`.
