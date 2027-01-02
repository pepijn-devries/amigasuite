# Create a New Amiga Font Contents Index File

Scans a local directory or an
[adfExplorer::virtual_path](https://pepijn-devries.github.io/adfExplorer/reference/virtual_path.html)
containing Amiga bitmap `diskfont` size files (such as `"topaz/8"` and
`"topaz/9"`) and builds a binary `.font` directory index
(`file_type = "font-contents"`).

## Usage

``` r
new_font_contents(path, font_name = NULL, file_id = c("FCH_ID", "TFCH_ID"))
```

## Arguments

- path:

  Character path to a local directory containing `diskfont` files, or an
  `adfExplorer` `virtual_path` object pointing to a font subdirectory on
  an Amiga disk image (for example, `"FONTS/myfont"`).

- font_name:

  Optional character string specifying the base font folder name written
  into each `fc_FileName` entry (for example, `"myfont/8"`). Defaults to
  `NULL`, which uses `basename(as.character(path))`.

- file_id:

  Character string specifying the `.font` header magic ID: either
  `"FCH_ID"` (`0x0F00`, standard `FontContents`, default) or `"TFCH_ID"`
  (`0x0F02`, `TFontContents`).

## Value

An `amiga_raw` object with `file_type = "font-contents"`.

## See also

[`new_diskfont()`](https://pepijn-devries.github.io/amigasuite/reference/new_diskfont.md),
[`read_amiga_raw()`](https://pepijn-devries.github.io/amigasuite/reference/read_amiga_raw.md),
[`write_amiga_raw()`](https://pepijn-devries.github.io/amigasuite/reference/write_amiga_raw.md)

## Examples

``` r
tmp_dir <- file.path(tempdir(), "demo")
dir.create(tmp_dir, showWarnings = FALSE)
write_amiga_raw(new_diskfont("demo", y_size = 8L), file.path(tmp_dir, "8"))
write_amiga_raw(new_diskfont("demo", y_size = 9L), file.path(tmp_dir, "9"))

fc <- new_font_contents(tmp_dir)
print(fc)
#> <amiga_font_contents / amiga_raw> 524 bytes | 13 mapped nodes
unlink(tmp_dir, recursive = TRUE)
```
