# Extract the Structural Chunk Map of an `amiga_raw` Object

Extract the Structural Chunk Map of an `amiga_raw` Object

## Usage

``` r
chunk_map(x)
```

## Arguments

- x:

  An object inheriting from `"amiga_raw"`.

## Value

A `data.frame` mapping byte offsets and lengths.

## Examples

``` r
mod <- read_amiga_raw(system.file("example-files", "mod.intro", package = "amigasuite"))
head(chunk_map(mod))
#>   node_id parent_id index                        path          chunk_type
#> 1       1        NA     1                        root           file_body
#> 2       2         1     1             root/ModuleName           file_body
#> 3       3         1     1          root/SampleInfo[1] tracker_sample_info
#> 4       4         3     1     root/SampleInfo[1]/Name tracker_sample_info
#> 5       5         3     1   root/SampleInfo[1]/Length tracker_sample_info
#> 6       6         3     1 root/SampleInfo[1]/Finetune tracker_sample_info
#>   field_name offset byte_length pad_bytes   var_interpreter
#> 1       root      0        9214         0            struct
#> 2 ModuleName      0          20         0 string_nullpadded
#> 3 SampleInfo     20          30         0            struct
#> 4       Name     20          22         0 string_nullpadded
#> 5     Length     42           2         0            uint16
#> 6   Finetune     44           1         0              int8
```
