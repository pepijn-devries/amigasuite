encode_format_struct <- function(ftype, ctype, fields = list()) {
  sub <- .format_lib[.format_lib$file_type == ftype & .format_lib$chunk_type == ctype, , drop = FALSE]
  if (nrow(sub) == 0L) {
    stop(sprintf("No schema rows found for '%s:%s'.", ftype, ctype), call. = FALSE)
  }
  parts <- lapply(seq_len(nrow(sub)), function(k) {
    fname <- sub$field_name[k]
    interp <- sub$var_interpreter[k]
    blen <- suppressWarnings(as.numeric(sub$byte_length[k]))
    val <- if (fname %in% names(fields)) {
      fields[[fname]]
    } else if (!is.na(blen) && interp == "raw") {
      raw(as.integer(blen))
    } else if (!is.na(blen) && interp %in% c("uint8", "int8", "uint16", "int16", "uint32", "int32")) {
      0L
    } else if (!is.na(blen) && interp %in% c("string_ascii", "string_nullpadded")) {
      ""
    } else {
      stop(sprintf("Missing required variable-length field '%s' for '%s:%s'.", fname, ftype, ctype), call. = FALSE)
    }
    cpp_encode_chunk(val, interp, blen, context = NULL)
  })
  unlist(parts, use.names = FALSE)
}

#' Create a New Blank Amiga Bitmap Diskfont
#'
#' Constructs a valid Amiga loadable hunk executable font (`file_type = "diskfont"`)
#' initialised with blank glyphs across `lo_char..hi_char` (plus the trailing
#' `.notdef` fallback glyph). Individual character bitmaps can then be extracted
#' and replaced using [amiga_glyphs()] and [amiga_glyphs<-()].
#'
#' @param name Character string specifying the font name (truncated or padded to
#'   31 characters). Defaults to `"custom"`.
#' @param x_size Integer nominal character width in pixels. Defaults to `8L`.
#' @param y_size Integer character height in pixels. Defaults to `8L`.
#' @param baseline Integer distance in pixels from the top of the character cell
#'   to the baseline (`0 <= baseline < y_size`). Defaults to
#'   `max(0L, y_size - 2L)`.
#' @param lo_char Integer ASCII/ISO-8859-1 code of the first defined glyph
#'   (`0..255`). Defaults to `32L` (space).
#' @param hi_char Integer ASCII/ISO-8859-1 code of the last defined glyph
#'   (`lo_char..255`). Defaults to `126L` (`"~"`).
#' @param proportional Logical; if `TRUE`, sets the `PROPORTIONAL` flag
#'   (`0x0020`) and allocates `CharSpace` and `CharKern` tables alongside
#'   `CharLoc`. Defaults to `FALSE` (fixed-width font).
#' @param bold_smear Integer pixel smear distance used for algorithmic bolding.
#'   Defaults to `1L`.
#' @param glyphs Optional named list of 1-bit `amiga_bitmap` objects (or
#'   matrices coercible via [as_amiga_bitmap()]) used to populate specific
#'   characters immediately upon creation. List names must match characters
#'   within `lo_char..hi_char` (or `".notdef"`), and each glyph must have height
#'   `y_size`. Defaults to `NULL` (all glyphs initialised as blank).
#' @param ... Ignored.
#' @returns An `amiga_raw` object with `file_type = "diskfont"`.
#' @seealso [amiga_glyphs()], [amiga_glyphs<-()], [read_amiga_raw()],
#'   [write_amiga_raw()]
#' @examples
#' # Create a blank 8x8 bitmap font
#' fnt <- new_diskfont(name = "myfont", x_size = 8L, y_size = 8L)
#'
#' # Draw an 8x8 'A' glyph from scratch as a 1-bit amiga_bitmap
#' mat_a <- matrix("#000000", nrow = 8L, ncol = 8L)
#' mat_a[2L, 4:5] <- "#FFFFFF"
#' mat_a[3L, c(3L, 6L)] <- "#FFFFFF"
#' mat_a[4L, c(2L, 7L)] <- "#FFFFFF"
#' mat_a[5L, 2:7] <- "#FFFFFF"
#' mat_a[6:7, c(2L, 7L)] <- "#FFFFFF"
#' bmp_a <- as_amiga_bitmap(mat_a, depth = 1L)
#'
#' # Replace the 'A' glyph in the font and plot it
#' glyphs <- amiga_glyphs(fnt)
#' glyphs[["A"]] <- bmp_a
#' amiga_glyphs(fnt) <- glyphs
#' plot(amiga_glyphs(fnt)[["A"]])
#' @export
new_diskfont <- function(
    name = "custom", x_size = 8L, y_size = 8L,
    baseline = max(0L, as.integer(y_size) - 2L),
    lo_char = 32L, hi_char = 126L,
    proportional = FALSE, bold_smear = 1L, glyphs = NULL, ...
) {
  nm <- substr(as.character(name)[1L] %||% "custom", 1L, 31L)
  if (!nzchar(nm)) nm <- "custom"
  xs <- as.integer(x_size)[1L]; ys <- as.integer(y_size)[1L]
  bl <- as.integer(baseline)[1L]; lo <- as.integer(lo_char)[1L]
  hi <- as.integer(hi_char)[1L]; bs <- as.integer(bold_smear)[1L]
  stopifnot(
    !is.na(xs), xs >= 1L, xs <= 255L,
    !is.na(ys), ys >= 1L, ys <= 255L,
    !is.na(bl), bl >= 0L, bl < ys,
    !is.na(lo), lo >= 0L, !is.na(hi), hi >= lo, hi <= 255L
  )
  
  ng <- (hi - lo) + 2L
  mod <- as.integer(((xs + 15L) %/% 16L) * 2L)
  sbytes <- mod * ys
  nb <- cpp_encode_chunk(nm, "string_null", NA_real_, NULL)
  nlen <- as.integer(((length(nb) + 1L) %/% 2L) * 2L)
  nblk <- c(nb, raw(nlen - length(nb)))
  
  o_cd <- 110L + nlen
  o_cl <- o_cd + sbytes
  isp <- isTRUE(proportional)
  o_cs <- if (isp) o_cl + ng * 4L else 0L
  o_ck <- if (isp) o_cs + ng * 2L else 0L
  blen <- if (isp) o_ck + ng * 2L else o_cl + ng * 4L
  
  cpad <- as.integer(((blen + 3L) %/% 4L) * 4L)
  clongs <- as.integer(cpad %/% 4L)
  fl <- if (isp) bitwOr(0x40L, 0x20L) else 0x40L
  
  nd <- c(raw(8L), as.raw(c(12L, 0L)), cpp_encode_chunk(110L, "uint32", 4, NULL))
  ms <- c(nd, raw(4L), as.raw(c(0L, 52L)))
  
  sch <- .format_lib[.format_lib$file_type == "diskfont" & .format_lib$chunk_type == "file_body", , drop = FALSE][1:29, ]
  kv <- list(
    HunkHeader = 0x3F3, NumHunks = 1L, HunkSizeSpec = clongs,
    HunkCodeMagic = 0x3E9, CodeLongwords = clongs,
    ReturnCode = as.raw(c(0x70, 0x64, 0x4E, 0x75)),
    dfh_Node = nd, dfh_FileID = 0x0F80L, dfh_Revision = 1L, dfh_Name = nm,
    tf_Message = ms, tf_YSize = ys, tf_Flags = fl,
    tf_XSize = xs, tf_Baseline = bl, tf_BoldSmear = bs,
    tf_LoChar = lo, tf_HiChar = hi,
    tf_CharData = o_cd, tf_Modulo = mod, tf_CharLoc = o_cl,
    tf_CharSpace = o_cs, tf_CharKern = o_ck
  )
  
  hdr <- unlist(lapply(seq_len(nrow(sch)), function(idx) {
    fn <- sch$field_name[idx]
    tp <- if (fn == "dfh_Name") "string_nullpadded" else sch$var_interpreter[idx]
    sz <- as.numeric(sch$byte_length[idx])
    val <- if (fn %in% names(kv)) kv[[fn]] else if (tp == "raw") raw(sz) else 0L
    cpp_encode_chunk(val, tp, sz, NULL)
  }), use.names = FALSE)
  
  cl <- cpp_encode_chunk(rep(c(0L, xs), ng), "uint16", ng * 4L, NULL)
  pr <- if (isp) {
    c(cpp_encode_chunk(rep(xs, ng), "int16", ng * 2L, NULL),
      cpp_encode_chunk(rep(0L, ng), "int16", ng * 2L, NULL))
  } else raw(0L)
  
  rl <- c(14L, 66L, 92L, 98L, if (isp) c(102L, 106L))
  tl <- cpp_encode_chunk(c(0x3EC, length(rl), 0L, rl, 0L, 0x3F2), "uint32", (length(rl) + 5L) * 4L, NULL)
  
  fnt <- new_amiga_raw(c(hdr, nblk, raw(sbytes), cl, pr, raw(cpad - blen), tl), file_type = "diskfont")
  if (!is.null(glyphs)) {
    g <- amiga_glyphs(fnt)
    g[names(glyphs)] <- lapply(glyphs, function(m) if (inherits(m, "amiga_bitmap")) m else as_amiga_bitmap(m, depth = 1L))
    amiga_glyphs(fnt) <- g
  }
  fnt
}

#' Create a New Amiga Font Contents Index File
#'
#' Scans a local directory or an [adfExplorer::virtual_path] containing Amiga
#' bitmap `diskfont` size files (such as `"topaz/8"` and `"topaz/9"`) and
#' builds a binary `.font` directory index (`file_type = "font-contents"`).
#'
#' @param path Character path to a local directory containing `diskfont` files,
#'   or an `adfExplorer` `virtual_path` object pointing to a font subdirectory
#'   on an Amiga disk image (for example, `"FONTS/myfont"`).
#' @param font_name Optional character string specifying the base font folder
#'   name written into each `fc_FileName` entry (for example, `"myfont/8"`).
#'   Defaults to `NULL`, which uses `basename(as.character(path))`.
#' @param file_id Character string specifying the `.font` header magic ID:
#'   either `"FCH_ID"` (`0x0F00`, standard `FontContents`, default) or
#'   `"TFCH_ID"` (`0x0F02`, `TFontContents`).
#'
#' @return An `amiga_raw` object with `file_type = "font-contents"`.
#' @seealso [new_diskfont()], [read_amiga_raw()], [write_amiga_raw()]
#' @examples
#' tmp_dir <- file.path(tempdir(), "demo")
#' dir.create(tmp_dir, showWarnings = FALSE)
#' write_amiga_raw(new_diskfont("demo", y_size = 8L), file.path(tmp_dir, "8"))
#' write_amiga_raw(new_diskfont("demo", y_size = 9L), file.path(tmp_dir, "9"))
#'
#' fc <- new_font_contents(tmp_dir)
#' print(fc)
#' unlink(tmp_dir, recursive = TRUE)
#' @include glyphs.R
#' @export
new_font_contents <- function(path,
                              font_name = NULL,
                              file_id = c("FCH_ID", "TFCH_ID")) {
  file_id <- match.arg(file_id)
  is_vpath <- inherits(path, "virtual_path")
  
  if (is_vpath) {
    if (!requireNamespace("adfExplorer", quietly = TRUE)) {
      stop("Package 'adfExplorer' is required to read 'virtual_path' directories.", call. = FALSE)
    }
    entries <- adfExplorer::list_adf_entries(path)
    files <- lapply(seq_along(entries), function(i) entries[i])
    base_dir <- sub("^.*:", "", basename(as.character(path)[1L]))
  } else {
    if (!is.character(path) || length(path) != 1L || !dir.exists(path)) {
      stop("`path` must be an existing directory or an 'adfExplorer' virtual_path.", call. = FALSE)
    }
    files <- list.files(path, full.names = TRUE)
    base_dir <- basename(normalizePath(path, mustWork = FALSE))
  }
  
  font_dir <- if (is.null(font_name)) base_dir else as.character(font_name)[1L]
  if (!nzchar(font_dir)) {
    stop("`font_name` cannot be empty.", call. = FALSE)
  }
  
  # Read candidate files and retain valid diskfont objects
  fonts <- list()
  for (f in files) {
    if (!is_vpath && dir.exists(f)) next
    obj <- tryCatch(read_amiga_raw(f), error = function(e) NULL)
    if (inherits(obj, "amiga_raw") && identical(attr(obj, "file_type"), "diskfont")) {
      fonts[[length(fonts) + 1L]] <- list(
        file  = if (is_vpath) basename(as.character(f)[1L]) else basename(as.character(f)),
        ysize = as.integer(obj$tf_YSize),
        style = as.integer(attr(obj$tf_Style, "raw_value") %||% 0L),
        flags = as.integer(attr(obj$tf_Flags, "raw_value") %||% 0L)
      )
    }
  }
  
  if (length(fonts) == 0L) {
    stop("No valid 'diskfont' files found in `path`.", call. = FALSE)
  }
  
  # Sort entries in ascending order of vertical size (fc_YSize)
  fonts <- fonts[order(vapply(fonts, `[[`, integer(1L), "ysize"))]
  
  id_val <- as.integer(reverse_lookup(file_id, "FontFileID", mode = "singular"))
  hdr_raw <- c(
    cpp_encode_chunk(id_val, "uint16", 2, NULL),
    cpp_encode_chunk(length(fonts), "uint16", 2, NULL)
  )
  
  entries_raw <- unlist(lapply(fonts, function(fn) {
    rel_path <- paste0(font_dir, "/", fn$file)
    if (nchar(rel_path) > 255L) {
      stop(sprintf("Relative font path '%s' exceeds 255 characters.", rel_path), call. = FALSE)
    }
    c(
      cpp_encode_chunk(rel_path, "string_nullpadded", 256, NULL),
      cpp_encode_chunk(fn$ysize, "uint16", 2, NULL),
      cpp_encode_chunk(fn$style, "uint8", 1, NULL),
      cpp_encode_chunk(fn$flags, "uint8", 1, NULL)
    )
  }), use.names = FALSE)
  
  new_amiga_raw(c(hdr_raw, entries_raw), file_type = "font-contents")
}