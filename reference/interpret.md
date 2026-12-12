# Interpret a mapped chunk or field from an amiga_raw object

Interpret a mapped chunk or field from an amiga_raw object

## Usage

``` r
interpret(x, target, simplify = TRUE, lookup = TRUE)
```

## Arguments

- x:

  An `"amiga_raw"` object.

- target:

  Character path (e.g. `"root/ModuleName"`), unique field name (e.g.
  `"ModuleName"`), or integer `node_id` from `chunk_map(x)`.

- simplify:

  Logical; if `TRUE` (default), uniform `struct_list` containers (such
  as ProTracker `SampleInfo[1..31]`) are simplified into a `data.frame`.

- lookup:

  Logical; if `TRUE` (default), integer codes are translated via
  `.lookup_lib` when `interpret_dependencies` specifies a lookup table.

## Value

A decoded `"amiga_val"` vector, `data.frame`, or `list`.
