# amigasuite

`amigasuite` provides a declarative binary file mapper and bidirectional
C++ codec for classic Commodore Amiga formats, including system
configurations, ProTracker modules, AmigaBASIC files, bitmap fonts,
Workbench icons, and Interchange File Format (IFF) containers. Files
stay stored losslessly as raw byte vectors paired with structural offset
maps so individual fields can be decoded on demand and edited in place.

## Installation

You can install the development version of amigasuite from
[GitHub](https://github.com/) with:

``` r

# install.packages("pak")
pak::pak("pepijn-devries/amigasuite")
```

## Example

``` r

library(amigasuite)

iff_path <- system.file("example-files", "logo-32colour.iff", package = "amigasuite")
iff_obj  <- read_amiga_raw(iff_path)
print(iff_obj)
#> <amiga_iff_ilbm / amiga_iff / amiga_raw> 29,360 bytes | 36 mapped nodes
#> Source: logo-32colour.iff

## From this object we can easily extract fields
iff_obj$ChunkSize
#> <amiga_val:uint32>
#> [1] 29352

## And we can plot aspects of the object
plot(iff_obj, interpolate = TRUE)
```

![](reference/figures/README-example-1.png)
