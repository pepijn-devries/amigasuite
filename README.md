
<!-- README.md is generated from README.Rmd. Please edit that file -->

# amigasuite <a href="https://pepijn-devries.github.io/amigasuite/"><img src="man/figures/logo.svg" align="right" height="139" alt="amigasuite website" /></a>

<!-- badges: start -->

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![R-CMD-check](https://github.com/pepijn-devries/amigasuite/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/pepijn-devries/amigasuite/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/pepijn-devries/amigasuite/graph/badge.svg)](https://app.codecov.io/gh/pepijn-devries/amigasuite)
<!-- badges: end -->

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

<img src="man/figures/README-example-1.png" alt="" width="221px" />
