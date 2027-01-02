# Coerce an Object to a Workbench Icon

Converts an `amiga_bitmap` (or any object coercible via
[`as_amiga_bitmap()`](https://pepijn-devries.github.io/amigasuite/reference/as_amiga_bitmap.md),
such as a matrix or `raster`) into a binary Amiga Workbench icon file
(`file_type = "workbench-icon"`). Supports single-image (`IMAGE_MODE`),
backfill (`BACKFILL_MODE`), and two-state selected-image
(`TWO_IMAGE_MODE`) highlight modes across OS 1.x and OS 2.0+ revisions,
along with `ToolTypes`, `DefaultTool`, and `DrawerData` metadata.

## Usage

``` r
as_workbench_icon(x, ...)

# Default S3 method
as_workbench_icon(
  x,
  selected_image = NULL,
  mode = c("auto", "BACKFILL_MODE", "TWO_IMAGE_MODE", "IMAGE_MODE"),
  type = c("WBTOOL", "WBPROJECT", "WBDRAWER", "WBDISK", "WBGARBAGE", "WBDEVICE",
    "WBKICK", "WBAPPICON"),
  default_tool = NULL,
  tool_types = NULL,
  tool_window = NULL,
  stack_size = 4096L,
  current_x = NULL,
  current_y = NULL,
  revision = c("OS2.x", "OS1.x"),
  ...
)

# S3 method for class 'amiga_bitmap'
as_workbench_icon(
  x,
  selected_image = NULL,
  mode = c("auto", "BACKFILL_MODE", "TWO_IMAGE_MODE", "IMAGE_MODE"),
  type = c("WBTOOL", "WBPROJECT", "WBDRAWER", "WBDISK", "WBGARBAGE", "WBDEVICE",
    "WBKICK", "WBAPPICON"),
  default_tool = NULL,
  tool_types = NULL,
  tool_window = NULL,
  stack_size = 4096L,
  current_x = NULL,
  current_y = NULL,
  revision = c("OS2.x", "OS1.x"),
  ...
)
```

## Arguments

- x:

  An `amiga_bitmap` object representing the normal (unselected) icon
  image, or an object coercible via
  [`as_amiga_bitmap()`](https://pepijn-devries.github.io/amigasuite/reference/as_amiga_bitmap.md).

- ...:

  Additional arguments passed to
  [`as_amiga_bitmap()`](https://pepijn-devries.github.io/amigasuite/reference/as_amiga_bitmap.md)
  when `x` or `selected_image` is not already an `amiga_bitmap`.

- selected_image:

  Optional `amiga_bitmap` (or coercible object) representing the
  selected (clicked) icon state. Defaults to `NULL`.

- mode:

  Character string specifying the Intuition gadget highlight mode:
  `"auto"` (default; selects `"TWO_IMAGE_MODE"` when `selected_image` is
  supplied and `"BACKFILL_MODE"` otherwise), `"BACKFILL_MODE"`,
  `"TWO_IMAGE_MODE"`, or `"IMAGE_MODE"` (colour-complement highlight).

- type:

  Character string specifying the Workbench icon type: one of `"WBTOOL"`
  (default), `"WBPROJECT"`, `"WBDRAWER"`, `"WBDISK"`, `"WBGARBAGE"`,
  `"WBDEVICE"`, `"WBKICK"`, or `"WBAPPICON"`.

- default_tool:

  Optional character string specifying the path to the default
  application used to open a `"WBPROJECT"` icon (for example,
  `"SYS:Utilities/MultiView"`). Defaults to `NULL`.

- tool_types:

  Optional character vector of ToolType strings (for example,
  `c("DONOTWAIT", "FILETYPE=TEXT")`). Defaults to `NULL`.

- tool_window:

  Optional character string specifying a console window specification
  for Tool execution. Defaults to `NULL`.

- stack_size:

  Integer stack size in bytes allocated when launching a Tool. Defaults
  to `4096L`.

- current_x:

  Optional integer horizontal icon position on Workbench. Defaults to
  `NULL`, which encodes `0x80000000` (`NO_ICON_POSITION`).

- current_y:

  Optional integer vertical icon position on Workbench. Defaults to
  `NULL`, which encodes `0x80000000` (`NO_ICON_POSITION`).

- revision:

  Character string specifying the icon format revision: either `"OS2.x"`
  (default, writes 6-byte `DrawerData2` for drawer/disk icons) or
  `"OS1.x"`.

## Value

An `amiga_raw` object with `file_type = "workbench-icon"`.

## See also

[`new_workbench_icon()`](https://pepijn-devries.github.io/amigasuite/reference/new_workbench_icon.md),
[`as_amiga_bitmap()`](https://pepijn-devries.github.io/amigasuite/reference/as_amiga_bitmap.md),
[`read_amiga_raw()`](https://pepijn-devries.github.io/amigasuite/reference/read_amiga_raw.md),
[`write_amiga_raw()`](https://pepijn-devries.github.io/amigasuite/reference/write_amiga_raw.md)

## Examples

``` r
mat <- matrix(c(
  "#0055AA", "#0055AA", "#0055AA", "#0055AA",
  "#0055AA", "#FFFFFF", "#FFFFFF", "#0055AA",
  "#0055AA", "#FFFFFF", "#FFFFFF", "#0055AA",
  "#0055AA", "#0055AA", "#0055AA", "#0055AA"
), nrow = 4, ncol = 4, byrow = TRUE)

bmp <- as_amiga_bitmap(mat, depth = 2L)
icon <- as_workbench_icon(bmp, mode = "BACKFILL_MODE", type = "WBTOOL")
print(icon)
#> <amiga_workbench_icon / amiga_raw> 114 bytes | 39 mapped nodes
```
