# Create an Amiga Indexed Bitmap Object

Create an Amiga Indexed Bitmap Object

## Usage

``` r
new_amiga_bitmap(
  data,
  depth,
  mode = "indexed",
  palette = NULL,
  pixel_aspect = 1,
  plane_pick = 0L,
  plane_on_off = 0L,
  compression = c("none", "byterun1")
)
```

## Arguments

- data:

  Integer matrix of color index values (rows = height, cols = width).

- depth:

  Integer bitplane depth.

- mode:

  Character bitmap mode (e.g., `"indexed"`, `"ham6"`, `"ham8"`,
  `"ehb"`).

- palette:

  Optional character vector of hex colors (e.g., `"#0055AA"`).

- pixel_aspect:

  TODO

- plane_pick:

  Integer bitmask of stored bitplanes (for Intuition `Image`).

- plane_on_off:

  Integer bitmask of static bitplanes (for Intuition `Image`).

- compression:

  TODO

## Value

An S3 object of class `c("amiga_bitmap", "matrix", "array")`.
