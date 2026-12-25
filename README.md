
<!-- README.md is generated from README.Rmd. Please edit that file -->

# amigasuite <a href="https://pepijn-devries.github.io/amigasuite/"><img src="man/figures/logo.svg" align="right" height="139" alt="amigasuite website" /></a>

<!-- badges: start -->

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![R-CMD-check](https://github.com/pepijn-devries/amigasuite/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/pepijn-devries/amigasuite/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/pepijn-devries/amigasuite/graph/badge.svg)](https://app.codecov.io/gh/pepijn-devries/amigasuite)
<!-- badges: end -->

The `amigasuite` a declarative binary file mapper and bidirectional C++
codec for classic Commodore Amiga file formats, including system
configurations, ProTracker modules, and Interchange File Format (IFF)
containers. Binary files are retained losslessly as raw byte vectors
annotated with structural offset maps, allowing fields to be decoded on
demand with proper big-endian handling and re-encoded for round-trip
editing.

## Installation

You can install the development version of amigasuite from
[GitHub](https://github.com/) with:

``` r
# install.packages("pak")
pak::pak("pepijn-devries/amigasuite")
```

## Example

TODO
