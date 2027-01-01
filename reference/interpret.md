# Interpret a Mapped Chunk or Field from an `amiga_raw` Object

Interpret a Mapped Chunk or Field from an `amiga_raw` Object

## Usage

``` r
interpret(x, target, simplify = TRUE, lookup = TRUE)
```

## Arguments

- x:

  An `"amiga_raw"` object.

- target:

  Character path (e.g. `"root/ModuleName"`), unique field name (e.g.
  `"ModuleName"`), or integer `node_id` from
  [`chunk_map()`](https://pepijn-devries.github.io/amigasuite/reference/chunk_map.md).
  It also target accepts a `struct_list` group name (e.g. `"SampleInfo"`
  or `"root/SampleInfo"`)

- simplify:

  Logical; if `TRUE` (default), uniform `struct_list` containers (such
  as ProTracker `SampleInfo[1..31]`) are simplified into a `data.frame`.

- lookup:

  Logical; if `TRUE` (default), integer codes are translated via
  `.lookup_lib` when `interpret_dependencies` specifies a lookup table.

## Value

A decoded `"amiga_val"` vector, `data.frame`, or `list`. Non-uniform or
`simplify = FALSE` list groups return an `amiga_struct_list` object

## See also

[`chunk_map()`](https://pepijn-devries.github.io/amigasuite/reference/chunk_map.md),
\[`[[.amiga_raw`\],
[`$.amiga_raw`](https://pepijn-devries.github.io/amigasuite/reference/cash-.amiga_raw.md)

## Examples

``` r
mod <- read_amiga_raw(system.file("example-files", "mod.intro", package = "amigasuite"))
interpret(mod, "ModuleName")
#> <amiga_val:string_nullpadded>
#> [1] "intro"
head(interpret(mod, "SampleInfo"))
#>                  Name Length Finetune Volume Wloopstart Wloopend
#> 1  by pepijn de vries    520        0     64        381      138
#> 2    a.k.a. freeze ii    965        0     43          0        1
#> 3 created in the late    459        0     64        397       61
#> 4       nineties on a     73        0     27         12       61
#> 5 commodore amiga 500      0        0      0          0        1
#> 6                          0        0      0          0        1
```
