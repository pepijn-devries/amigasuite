# Create a New Amiga System Configuration

Constructs a 232-byte Amiga Workbench `system-configuration`
(`struct Preferences`) object (`file_type = "system-configuration"`)
initialised from the default template bundled in `inst/example-files/`,
optionally applying named field updates in place.

## Usage

``` r
new_system_configuration(...)
```

## Arguments

- ...:

  Optional named field values to update on the returned
  `system-configuration` object (for example, `BaudRate = "BAUD_19200"`
  or `LaceWB = "LACE"`).

## Value

An `amiga_raw` object with `file_type = "system-configuration"`.

## See also

[`read_amiga_raw()`](https://pepijn-devries.github.io/amigasuite/reference/read_amiga_raw.md),
[`write_amiga_raw()`](https://pepijn-devries.github.io/amigasuite/reference/write_amiga_raw.md)

## Examples

``` r
cfg <- new_system_configuration(BaudRate = "BAUD_19200", LaceWB = "LACE")
print(cfg)
#> <amiga_system_configuration / amiga_raw> 232 bytes | 57 mapped nodes
#> Source: system-configuration
```
