# Create a New Workbench Icon Using Default Artwork

Constructs a new binary Amiga Workbench icon
(`file_type = "workbench-icon"`) using the default normal and selected
bitmaps bundled in `inst/example-files/icons/` for the requested `type`
(`"WBTOOL"`, `"WBPROJECT"`, `"WBDRAWER"`, `"WBDISK"`, `"WBGARBAGE"`,
`"WBDEVICE"`, `"WBKICK"`, or `"WBAPPICON"`), then delegates to
[`as_workbench_icon()`](https://pepijn-devries.github.io/amigasuite/reference/as_workbench_icon.md).

## Usage

``` r
new_workbench_icon(
  type = c("WBTOOL", "WBPROJECT", "WBDRAWER", "WBDISK", "WBGARBAGE", "WBDEVICE",
    "WBKICK", "WBAPPICON"),
  image = NULL,
  selected_image = NULL,
  ...
)
```

## Arguments

- type:

  Character string specifying the Workbench icon type: one of `"WBTOOL"`
  (default), `"WBPROJECT"`, `"WBDRAWER"`, `"WBDISK"`, `"WBGARBAGE"`,
  `"WBDEVICE"`, `"WBKICK"`, or `"WBAPPICON"`.

- image:

  Optional `amiga_bitmap` (or object coercible via
  [`as_amiga_bitmap()`](https://pepijn-devries.github.io/amigasuite/reference/as_amiga_bitmap.md))
  to override the default normal-state icon artwork. Defaults to `NULL`
  (uses the bundled template icon for `type`).

- selected_image:

  Optional `amiga_bitmap` (or coercible object) to override the default
  selected-state icon artwork. Defaults to `NULL` (uses the bundled
  selected-state image when present in the template).

- ...:

  Arguments passed on to
  [`as_workbench_icon`](https://pepijn-devries.github.io/amigasuite/reference/as_workbench_icon.md)

  `mode`

  :   Character string specifying the Intuition gadget highlight mode:
      `"auto"` (default; selects `"TWO_IMAGE_MODE"` when
      `selected_image` is supplied and `"BACKFILL_MODE"` otherwise),
      `"BACKFILL_MODE"`, `"TWO_IMAGE_MODE"`, or `"IMAGE_MODE"`
      (colour-complement highlight).

  `default_tool`

  :   Optional character string specifying the path to the default
      application used to open a `"WBPROJECT"` icon (for example,
      `"SYS:Utilities/MultiView"`). Defaults to `NULL`.

  `tool_types`

  :   Optional character vector of ToolType strings (for example,
      `c("DONOTWAIT", "FILETYPE=TEXT")`). Defaults to `NULL`.

  `tool_window`

  :   Optional character string specifying a console window
      specification for Tool execution. Defaults to `NULL`.

  `stack_size`

  :   Integer stack size in bytes allocated when launching a Tool.
      Defaults to `4096L`.

  `current_x`

  :   Optional integer horizontal icon position on Workbench. Defaults
      to `NULL`, which encodes `0x80000000` (`NO_ICON_POSITION`).

  `current_y`

  :   Optional integer vertical icon position on Workbench. Defaults to
      `NULL`, which encodes `0x80000000` (`NO_ICON_POSITION`).

  `revision`

  :   Character string specifying the icon format revision: either
      `"OS2.x"` (default, writes 6-byte `DrawerData2` for drawer/disk
      icons) or `"OS1.x"`.

## Value

An `amiga_raw` object with `file_type = "workbench-icon"`.

## See also

[`as_workbench_icon()`](https://pepijn-devries.github.io/amigasuite/reference/as_workbench_icon.md),
[`as_amiga_bitmap()`](https://pepijn-devries.github.io/amigasuite/reference/as_amiga_bitmap.md),
[`read_amiga_raw()`](https://pepijn-devries.github.io/amigasuite/reference/read_amiga_raw.md),
[`write_amiga_raw()`](https://pepijn-devries.github.io/amigasuite/reference/write_amiga_raw.md)

## Examples

``` r
tool_icon <- new_workbench_icon(type = "WBTOOL", tool_types = "DONOTWAIT")
print(tool_icon)
#> <amiga_workbench_icon / amiga_raw> 424 bytes | 55 mapped nodes

drawer_icon <- new_workbench_icon(type = "WBDRAWER")
plot(drawer_icon)

```
