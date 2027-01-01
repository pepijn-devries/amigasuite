# Top-Level Field and Chunk Names for Tab-Completion

Top-Level Field and Chunk Names for Tab-Completion

## Usage

``` r
# S3 method for class 'amiga_raw'
names(x)
```

## Arguments

- x:

  An `"amiga_raw"` object.

## Value

Character vector of top-level field names under `root`.

## Examples

``` r
mod <- read_amiga_raw(system.file("example-files", "mod.intro", package = "amigasuite"))
names(mod)
#> [1] "ModuleName"         "SampleInfo"         "PatternOrderLength"
#> [4] "TrackerByte"        "PatternOrder"       "TrackerFlag"       
#> [7] "Patterns"           "Samples"           
```
