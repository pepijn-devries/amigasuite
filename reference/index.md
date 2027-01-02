# Package index

## Reading, Writing & File Inspection

Core functions for loading, validating, mapping, inspecting, and saving
raw Amiga files.

- [`read_amiga_raw()`](https://pepijn-devries.github.io/amigasuite/reference/read_amiga_raw.md)
  :

  Read a Classic Commodore Amiga File into an Indexed `raw` Object

- [`write_amiga_raw()`](https://pepijn-devries.github.io/amigasuite/reference/write_amiga_raw.md)
  :

  Write an `amiga_raw` Object Back to Disk Losslessly

- [`validate_amiga_raw()`](https://pepijn-devries.github.io/amigasuite/reference/validate_amiga_raw.md)
  :

  Validate Structural Invariants of an `amiga_raw` Object

- [`chunk_map()`](https://pepijn-devries.github.io/amigasuite/reference/chunk_map.md)
  :

  Extract the Structural Chunk Map of an `amiga_raw` Object

- [`interpret()`](https://pepijn-devries.github.io/amigasuite/reference/interpret.md)
  :

  Interpret a Mapped Chunk or Field from an `amiga_raw` Object

- [`print(`*`<amiga_raw>`*`)`](https://pepijn-devries.github.io/amigasuite/reference/print-amiga.md)
  [`print(`*`<amiga_val>`*`)`](https://pepijn-devries.github.io/amigasuite/reference/print-amiga.md)
  [`print(`*`<amiga_struct_list>`*`)`](https://pepijn-devries.github.io/amigasuite/reference/print-amiga.md)
  [`print(`*`<amiga_animation>`*`)`](https://pepijn-devries.github.io/amigasuite/reference/print-amiga.md)
  [`print(`*`<amiga_bitmap>`*`)`](https://pepijn-devries.github.io/amigasuite/reference/print-amiga.md)
  [`print(`*`<amiga_sample>`*`)`](https://pepijn-devries.github.io/amigasuite/reference/print-amiga.md)
  [`print(`*`<amiga_glyphs>`*`)`](https://pepijn-devries.github.io/amigasuite/reference/print-amiga.md)
  : Print Amiga Objects

- [`` `$`( ``*`<amiga_raw>`*`)`](https://pepijn-devries.github.io/amigasuite/reference/cash-.amiga_raw.md)
  :

  Extract and Interpret a Chunk or Field Using `$`

- [`` `[[`( ``*`<amiga_raw>`*`)`](https://pepijn-devries.github.io/amigasuite/reference/sub-sub-.amiga_raw.md)
  : Extract and Interpret a Chunk or Field by Name or Path

- [`names(`*`<amiga_raw>`*`)`](https://pepijn-devries.github.io/amigasuite/reference/names.amiga_raw.md)
  : Top-Level Field and Chunk Names for Tab-Completion

## Media Objects

Generic planar bitmaps, colour palettes, multi-frame animations, and PCM
audio samples.

- [`new_amiga_bitmap()`](https://pepijn-devries.github.io/amigasuite/reference/new_amiga_bitmap.md)
  : Create an Amiga Indexed Bitmap Object
- [`as_amiga_bitmap()`](https://pepijn-devries.github.io/amigasuite/reference/as_amiga_bitmap.md)
  : Convert a Raster or Colour Matrix to an Amiga Bitmap
- [`slice_amiga_bitmap()`](https://pepijn-devries.github.io/amigasuite/reference/slice_amiga_bitmap.md)
  : Slice rectangular sub-regions from an Amiga bitmap
- [`quantise_palette()`](https://pepijn-devries.github.io/amigasuite/reference/quantise_palette.md)
  : Quantise Colours from a Raster or Colour Matrix
- [`new_amiga_animation()`](https://pepijn-devries.github.io/amigasuite/reference/new_amiga_animation.md)
  [`` `[`( ``*`<amiga_animation>`*`)`](https://pepijn-devries.github.io/amigasuite/reference/new_amiga_animation.md)
  [`c(`*`<amiga_animation>`*`)`](https://pepijn-devries.github.io/amigasuite/reference/new_amiga_animation.md)
  : Construct an Amiga Animation Object
- [`as_amiga_animation()`](https://pepijn-devries.github.io/amigasuite/reference/as_amiga_animation.md)
  : Coerce Objects to an Amiga Animation
- [`validate_amiga_animation()`](https://pepijn-devries.github.io/amigasuite/reference/validate_amiga_animation.md)
  : Validate Structural Invariants of an Amiga Animation Object
- [`new_amiga_sample()`](https://pepijn-devries.github.io/amigasuite/reference/new_amiga_sample.md)
  [`summary(`*`<amiga_sample>`*`)`](https://pepijn-devries.github.io/amigasuite/reference/new_amiga_sample.md)
  : Construct an Amiga Audio Sample Object
- [`as_amiga_sample()`](https://pepijn-devries.github.io/amigasuite/reference/as_amiga_sample.md)
  : Coerce Objects to an Amiga Audio Sample

## Visualisation & Raster Conversion

Plotting Amiga media objects and converting them to standard R raster
graphics.

- [`plot(`*`<amiga_raw>`*`)`](https://pepijn-devries.github.io/amigasuite/reference/plot-amiga.md)
  [`plot(`*`<amiga_bitmap>`*`)`](https://pepijn-devries.github.io/amigasuite/reference/plot-amiga.md)
  [`plot(`*`<amiga_sample>`*`)`](https://pepijn-devries.github.io/amigasuite/reference/plot-amiga.md)
  :

  Plot an `amiga_raw` Object

- [`as.raster(`*`<amiga_bitmap>`*`)`](https://pepijn-devries.github.io/amigasuite/reference/as.raster-amiga.md)
  [`as.raster(`*`<amiga_raw>`*`)`](https://pepijn-devries.github.io/amigasuite/reference/as.raster-amiga.md)
  [`as.raster(`*`<amiga_animation>`*`)`](https://pepijn-devries.github.io/amigasuite/reference/as.raster-amiga.md)
  : Coerce Amiga Objects to a Raster Object

## Fonts

Amiga bitmap diskfonts, font contents indexes, and character glyph
collections.

- [`new_diskfont()`](https://pepijn-devries.github.io/amigasuite/reference/new_diskfont.md)
  : Create a New Blank Amiga Bitmap Diskfont

- [`new_font_contents()`](https://pepijn-devries.github.io/amigasuite/reference/new_font_contents.md)
  : Create a New Amiga Font Contents Index File

- [`amiga_glyphs()`](https://pepijn-devries.github.io/amigasuite/reference/amiga_glyphs.md)
  [`` `[`( ``*`<amiga_glyphs>`*`)`](https://pepijn-devries.github.io/amigasuite/reference/amiga_glyphs.md)
  [`` `[[`( ``*`<amiga_glyphs>`*`)`](https://pepijn-devries.github.io/amigasuite/reference/amiga_glyphs.md)
  [`` `$`( ``*`<amiga_glyphs>`*`)`](https://pepijn-devries.github.io/amigasuite/reference/amiga_glyphs.md)
  [`` `[[<-`( ``*`<amiga_glyphs>`*`)`](https://pepijn-devries.github.io/amigasuite/reference/amiga_glyphs.md)
  [`` `$<-`( ``*`<amiga_glyphs>`*`)`](https://pepijn-devries.github.io/amigasuite/reference/amiga_glyphs.md)
  [`` `[<-`( ``*`<amiga_glyphs>`*`)`](https://pepijn-devries.github.io/amigasuite/reference/amiga_glyphs.md)
  : Extract or Construct an Amiga Diskfont Glyph Collection

- [`` `amiga_glyphs<-`() ``](https://pepijn-devries.github.io/amigasuite/reference/amiga_glyphs-set.md)
  :

  Write an `amiga_glyphs` Collection Back into a Diskfont Object

## Module Trackers

ProTracker, SoundTracker, and FastTracker module files.

- [`new_tracker_module()`](https://pepijn-devries.github.io/amigasuite/reference/new_tracker_module.md)
  : Create a New ProTracker or SoundTracker Module

## IFF Files

Interchange File Format (IFF) containers for graphics, audio,
animations, and text.

- [`as_iff()`](https://pepijn-devries.github.io/amigasuite/reference/as_iff.md)
  : Convert an Amiga Media Object to an IFF Container

## Amiga BASIC

AmigaBASIC tokenised scripts, library BMAP files, and Bob/VSprite
shapes.

- [`new_amiga_basic()`](https://pepijn-devries.github.io/amigasuite/reference/new_amiga_basic.md)
  : Construct a Tokenised or Protected AmigaBASIC File Object
- [`as_amiga_basic_shape()`](https://pepijn-devries.github.io/amigasuite/reference/as_amiga_basic_shape.md)
  : Coerce an Object to an AmigaBASIC Shape

## Workbench Icons

Workbench `.info` icon files and Intuition highlight states.

- [`new_workbench_icon()`](https://pepijn-devries.github.io/amigasuite/reference/new_workbench_icon.md)
  : Create a New Workbench Icon Using Default Artwork
- [`as_workbench_icon()`](https://pepijn-devries.github.io/amigasuite/reference/as_workbench_icon.md)
  : Coerce an Object to a Workbench Icon

## System Files & Package Overview

Workbench system configuration preferences and package documentation.

- [`new_system_configuration()`](https://pepijn-devries.github.io/amigasuite/reference/new_system_configuration.md)
  : Create a New Amiga System Configuration
- [`amigasuite`](https://pepijn-devries.github.io/amigasuite/reference/amigasuite-package.md)
  [`amigasuite-package`](https://pepijn-devries.github.io/amigasuite/reference/amigasuite-package.md)
  : amigasuite: Tools for Reading and Interpreting Commodore Amiga File
  Formats
