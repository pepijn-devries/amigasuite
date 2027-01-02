#' Coerce an Object to a Workbench Icon
#'
#' Converts an [amiga_bitmap] (or any object coercible via [as_amiga_bitmap()],
#' such as a matrix or `raster`) into a binary Amiga Workbench icon file
#' (`file_type = "workbench-icon"`). Supports single-image (`IMAGE_MODE`),
#' backfill (`BACKFILL_MODE`), and two-state selected-image (`TWO_IMAGE_MODE`)
#' highlight modes across OS 1.x and OS 2.0+ revisions, along with `ToolTypes`,
#' `DefaultTool`, and `DrawerData` metadata.
#'
#' @param x An [amiga_bitmap] object representing the normal (unselected) icon
#'   image, or an object coercible via [as_amiga_bitmap()].
#' @param selected_image Optional [amiga_bitmap] (or coercible object)
#'   representing the selected (clicked) icon state. Defaults to `NULL`.
#' @param mode Character string specifying the Intuition gadget highlight mode:
#'   `"auto"` (default; selects `"TWO_IMAGE_MODE"` when `selected_image` is
#'   supplied and `"BACKFILL_MODE"` otherwise), `"BACKFILL_MODE"`,
#'   `"TWO_IMAGE_MODE"`, or `"IMAGE_MODE"` (colour-complement highlight).
#' @param type Character string specifying the Workbench icon type: one of
#'   `"WBTOOL"` (default), `"WBPROJECT"`, `"WBDRAWER"`, `"WBDISK"`,
#'   `"WBGARBAGE"`, `"WBDEVICE"`, `"WBKICK"`, or `"WBAPPICON"`.
#' @param default_tool Optional character string specifying the path to the
#'   default application used to open a `"WBPROJECT"` icon (for example,
#'   `"SYS:Utilities/MultiView"`). Defaults to `NULL`.
#' @param tool_types Optional character vector of ToolType strings (for
#'   example, `c("DONOTWAIT", "FILETYPE=TEXT")`). Defaults to `NULL`.
#' @param tool_window Optional character string specifying a console window
#'   specification for Tool execution. Defaults to `NULL`.
#' @param stack_size Integer stack size in bytes allocated when launching a
#'   Tool. Defaults to `4096L`.
#' @param current_x Optional integer horizontal icon position on Workbench.
#'   Defaults to `NULL`, which encodes `0x80000000` (`NO_ICON_POSITION`).
#' @param current_y Optional integer vertical icon position on Workbench.
#'   Defaults to `NULL`, which encodes `0x80000000` (`NO_ICON_POSITION`).
#' @param revision Character string specifying the icon format revision: either
#'   `"OS2.x"` (default, writes 6-byte `DrawerData2` for drawer/disk icons) or
#'   `"OS1.x"`.
#' @param ... Additional arguments passed to [as_amiga_bitmap()] when `x` or
#'   `selected_image` is not already an `amiga_bitmap`.
#'
#' @return An [amiga_raw] object with `file_type = "workbench-icon"`.
#' @seealso [new_workbench_icon()], [as_amiga_bitmap()], [read_amiga_raw()],
#'   [write_amiga_raw()]
#' @examples
#' mat <- matrix(c(
#'   "#0055AA", "#0055AA", "#0055AA", "#0055AA",
#'   "#0055AA", "#FFFFFF", "#FFFFFF", "#0055AA",
#'   "#0055AA", "#FFFFFF", "#FFFFFF", "#0055AA",
#'   "#0055AA", "#0055AA", "#0055AA", "#0055AA"
#' ), nrow = 4, ncol = 4, byrow = TRUE)
#'
#' bmp <- as_amiga_bitmap(mat, depth = 2L)
#' icon <- as_workbench_icon(bmp, mode = "BACKFILL_MODE", type = "WBTOOL")
#' print(icon)
#'
#' @export
as_workbench_icon <- function(x, ...) {
  UseMethod("as_workbench_icon")
}

#' @rdname as_workbench_icon
#' @export
as_workbench_icon.default <- function(x,
                                      selected_image = NULL,
                                      mode = c("auto", "BACKFILL_MODE", "TWO_IMAGE_MODE", "IMAGE_MODE"),
                                      type = c(
                                        "WBTOOL", "WBPROJECT", "WBDRAWER",
                                        "WBDISK", "WBGARBAGE", "WBDEVICE",
                                        "WBKICK", "WBAPPICON"
                                      ),
                                      default_tool = NULL,
                                      tool_types = NULL,
                                      tool_window = NULL,
                                      stack_size = 4096L,
                                      current_x = NULL,
                                      current_y = NULL,
                                      revision = c("OS2.x", "OS1.x"),
                                      ...) {
  bmp <- as_amiga_bitmap(x, ...)
  as_workbench_icon.amiga_bitmap(
    bmp,
    selected_image = selected_image,
    mode = mode,
    type = type,
    default_tool = default_tool,
    tool_types = tool_types,
    tool_window = tool_window,
    stack_size = stack_size,
    current_x = current_x,
    current_y = current_y,
    revision = revision,
    ...
  )
}

#' @rdname as_workbench_icon
#' @export
as_workbench_icon.amiga_bitmap <- function(x,
                                           selected_image = NULL,
                                           mode = c("auto", "BACKFILL_MODE", "TWO_IMAGE_MODE", "IMAGE_MODE"),
                                           type = c(
                                             "WBTOOL", "WBPROJECT", "WBDRAWER",
                                             "WBDISK", "WBGARBAGE", "WBDEVICE",
                                             "WBKICK", "WBAPPICON"
                                           ),
                                           default_tool = NULL,
                                           tool_types = NULL,
                                           tool_window = NULL,
                                           stack_size = 4096L,
                                           current_x = NULL,
                                           current_y = NULL,
                                           revision = c("OS2.x", "OS1.x"),
                                           ...) {
  mode <- match.arg(mode)
  type <- match.arg(type)
  revision <- match.arg(revision)
  
  type_code <- as.integer(reverse_lookup(type, "icon_header:ic_Type", mode = "singular"))
  rev_code <- as.integer(reverse_lookup(revision, "icon_gadget:ga_UserData", mode = "singular"))
  
  if (identical(mode, "auto")) {
    mode <- if (!is.null(selected_image)) "TWO_IMAGE_MODE" else "BACKFILL_MODE"
  }
  
  encode_icon_image <- function(bmp) {
    dims <- dim(bmp)
    h <- as.integer(dims[1L])
    w <- as.integer(dims[2L])
    d <- as.integer(attr(bmp, "depth") %||% 1L)
    if (h < 1L || w < 1L) {
      stop("Icon bitmap dimensions must be at least 1x1 pixels.", call. = FALSE)
    }
    if (d < 1L || d > 8L) {
      stop("Icon bitmap depth must be between 1 and 8 bitplanes.", call. = FALSE)
    }
    pick <- attr(bmp, "plane_pick")
    pick <- if (!is.null(pick) && pick > 0L) as.integer(pick) else as.integer((2L^d) - 1L)
    on_off <- as.integer(attr(bmp, "plane_on_off") %||% 0L)
    
    bmp_norm <- bmp
    attr(bmp_norm, "depth") <- d
    attr(bmp_norm, "layout") <- "sequential"
    attr(bmp_norm, "compression") <- "none"
    attr(bmp_norm, "plane_pick") <- pick
    attr(bmp_norm, "plane_on_off") <- on_off
    
    img_hdr <- c(
      cpp_encode_chunk(0L, "int16", 2, context = NULL),     # LeftEdge
      cpp_encode_chunk(0L, "int16", 2, context = NULL),     # TopEdge
      cpp_encode_chunk(w, "int16", 2, context = NULL),      # Width
      cpp_encode_chunk(h, "int16", 2, context = NULL),      # Height
      cpp_encode_chunk(d, "int16", 2, context = NULL),      # Depth
      cpp_encode_chunk(1, "uint32", 4, context = NULL),     # ImageDataPtr (non-zero)
      cpp_encode_chunk(pick, "uint8", 1, context = NULL),   # PlanePick
      cpp_encode_chunk(on_off, "uint8", 1, context = NULL), # PlaneOnOff
      cpp_encode_chunk(0, "uint32", 4, context = NULL)      # NextImagePtr
    )
    img_data <- cpp_encode_chunk(
      bmp_norm,
      "amiga_bitmap",
      NA_real_,
      context = list(layout = "sequential", compression = "none")
    )
    list(width = w, height = h, header = img_hdr, data = img_data)
  }
  
  encode_wb_long_string <- function(txt) {
    str_bytes <- cpp_encode_chunk(as.character(txt)[1L], "string_null", NA_real_, context = NULL)
    c(cpp_encode_chunk(length(str_bytes), "uint32", 4, context = NULL), str_bytes)
  }
  
  img1 <- encode_icon_image(x)
  
  has_img2 <- identical(mode, "TWO_IMAGE_MODE") || !is.null(selected_image)
  if (has_img2) {
    bmp2 <- if (is.null(selected_image)) {
      x
    } else if (inherits(selected_image, "amiga_bitmap")) {
      selected_image
    } else {
      as_amiga_bitmap(selected_image, ...)
    }
    img2 <- encode_icon_image(bmp2)
  } else {
    img2 <- NULL
  }
  
  # Gadget Flags: 0x0004 = IMAGE_MODE, 0x0001 = BACKFILL_MODE, 0x0002 = TWO_IMAGE_MODE
  ga_flags <- switch(
    mode,
    BACKFILL_MODE  = 5L, # 0x0001 | 0x0004
    TWO_IMAGE_MODE = 6L, # 0x0002 | 0x0004
    IMAGE_MODE     = 4L  # 0x0004 (complement highlight)
  )
  select_ptr <- if (has_img2) 1 else 0
  
  # 44-byte Intuition Gadget structure
  gadget_raw <- c(
    cpp_encode_chunk(0, "uint32", 4, context = NULL),            # NextGadget
    cpp_encode_chunk(0L, "int16", 2, context = NULL),            # LeftEdge
    cpp_encode_chunk(0L, "int16", 2, context = NULL),            # TopEdge
    cpp_encode_chunk(img1$width, "int16", 2, context = NULL),    # Width
    cpp_encode_chunk(img1$height, "int16", 2, context = NULL),   # Height
    cpp_encode_chunk(ga_flags, "uint16", 2, context = NULL),     # Flags
    cpp_encode_chunk(3L, "uint16", 2, context = NULL),           # Activation (RELVERIFY | GADGIMMEDIATE)
    cpp_encode_chunk(1L, "uint16", 2, context = NULL),           # GadgetType (BOOLGADGET)
    cpp_encode_chunk(1, "uint32", 4, context = NULL),            # GadgetRenderPtr
    cpp_encode_chunk(select_ptr, "uint32", 4, context = NULL),   # SelectRenderPtr
    cpp_encode_chunk(0, "uint32", 4, context = NULL),            # GadgetText
    cpp_encode_chunk(0, "uint32", 4, context = NULL),            # MutualExclude
    cpp_encode_chunk(0, "uint32", 4, context = NULL),            # SpecialInfo
    cpp_encode_chunk(0L, "uint16", 2, context = NULL),           # GadgetID
    cpp_encode_chunk(rev_code, "uint32", 4, context = NULL)      # UserData (revision)
  )
  
  has_default_tool <- !is.null(default_tool) && nzchar(default_tool)
  has_tool_types <- !is.null(tool_types) && length(tool_types) > 0L
  has_drawer_data <- type %in% c("WBDISK", "WBDRAWER", "WBGARBAGE")
  has_tool_window <- !is.null(tool_window) && nzchar(tool_window)
  
  # NO_ICON_POSITION = 0x80000000
  cx <- if (is.null(current_x)) -2147483648 else as.numeric(current_x)
  cy <- if (is.null(current_y)) -2147483648 else as.numeric(current_y)
  
  # 78-byte DiskObject header
  
  header_raw <- c(
    cpp_encode_chunk(0xE310L, "uint16", 2, context = NULL),                         # Magic
    cpp_encode_chunk(1L, "uint16", 2, context = NULL),                              # Version
    gadget_raw,                                                                     # Gadget (44 bytes)
    cpp_encode_chunk(type_code, "uint8", 1, context = NULL),                        # Type
    as.raw(0x00),                                                                   # Pad1
    cpp_encode_chunk(if (has_default_tool) 1 else 0, "uint32", 4, context = NULL),  # DefaultToolPtr
    cpp_encode_chunk(if (has_tool_types) 1 else 0, "uint32", 4, context = NULL),    # ToolTypesPtr
    cpp_encode_chunk(cx, "int32", 4, context = NULL),                               # CurrentX
    cpp_encode_chunk(cy, "int32", 4, context = NULL),                               # CurrentY
    cpp_encode_chunk(if (has_drawer_data) 1 else 0, "uint32", 4, context = NULL),   # DrawerDataPtr
    cpp_encode_chunk(if (has_tool_window) 1 else 0, "uint32", 4, context = NULL),   # ToolWindowPtr
    cpp_encode_chunk(as.integer(stack_size), "uint32", 4, context = NULL)           # StackSize
  )
  
  # Optional 56-byte DrawerData (48-byte NewWindow + CurrentX + CurrentY)
  
  drawer_raw <- if (has_drawer_data) {
    nw <- c(
      cpp_encode_chunk(50L, "int16", 2, context = NULL),   # LeftEdge
      cpp_encode_chunk(50L, "int16", 2, context = NULL),   # TopEdge
      cpp_encode_chunk(400L, "int16", 2, context = NULL),  # Width
      cpp_encode_chunk(150L, "int16", 2, context = NULL),  # Height
      raw(40L)                                             # Remaining NewWindow fields
    )
    c(nw, cpp_encode_chunk(0L, "int32", 4, context = NULL), cpp_encode_chunk(0L, "int32", 4, context = NULL))
  } else {
    raw(0L)
  }
  img1_raw <- c(img1$header, img1$data)
  img2_raw <- if (has_img2) c(img2$header, img2$data) else raw(0L)
  def_tool_raw <- if (has_default_tool) encode_wb_long_string(default_tool) else raw(0L)
  tool_types_raw <- if (has_tool_types) {
    tt_entries <- unlist(lapply(tool_types, encode_wb_long_string), use.names = FALSE)
    table_size <- (length(tool_types) + 1L) * 4
    c(cpp_encode_chunk(table_size, "uint32", 4, context = NULL), tt_entries)
  } else {
    raw(0L)
  }
  tool_win_raw <- if (has_tool_window) encode_wb_long_string(tool_window) else raw(0L)
  
  # Optional 6-byte OS 2.0+ DrawerData2 extension
  
  drawer2_raw <- if (has_drawer_data && rev_code >= 1L) {
    c(
      cpp_encode_chunk(0, "uint32", 4, context = NULL),   # Flags
      cpp_encode_chunk(1L, "uint16", 2, context = NULL)   # ViewModes (icon view)
    )
  } else {
    raw(0L)
  }
  full_raw <- c(
    header_raw,
    drawer_raw,
    img1_raw,
    img2_raw,
    def_tool_raw,
    tool_types_raw,
    tool_win_raw,
    drawer2_raw
  )
  new_amiga_raw(full_raw, file_type = "workbench-icon")
}

#' Create a New Workbench Icon Using Default Artwork
#'
#' Constructs a new binary Amiga Workbench icon (`file_type = "workbench-icon"`)
#' using the default normal and selected bitmaps bundled in
#' `inst/example-files/icons/` for the requested `type` (`"WBTOOL"`,
#' `"WBPROJECT"`, `"WBDRAWER"`, `"WBDISK"`, `"WBGARBAGE"`, `"WBDEVICE"`,
#' `"WBKICK"`, or `"WBAPPICON"`), then delegates to [as_workbench_icon()].
#'
#' @param type Character string specifying the Workbench icon type: one of
#'   `"WBTOOL"` (default), `"WBPROJECT"`, `"WBDRAWER"`, `"WBDISK"`,
#'   `"WBGARBAGE"`, `"WBDEVICE"`, `"WBKICK"`, or `"WBAPPICON"`.
#' @param image Optional `amiga_bitmap` (or object coercible via
#'   [as_amiga_bitmap()]) to override the default normal-state icon artwork.
#'   Defaults to `NULL` (uses the bundled template icon for `type`).
#' @param selected_image Optional `amiga_bitmap` (or coercible object) to
#'   override the default selected-state icon artwork. Defaults to `NULL`
#'   (uses the bundled selected-state image when present in the template).
#' @inheritDotParams as_workbench_icon -x -selected_image -type
#'
#' @returns An `amiga_raw` object with `file_type = "workbench-icon"`.
#' @seealso [as_workbench_icon()], [as_amiga_bitmap()], [read_amiga_raw()],
#'   [write_amiga_raw()]
#' @examples
#' tool_icon <- new_workbench_icon(type = "WBTOOL", tool_types = "DONOTWAIT")
#' print(tool_icon)
#'
#' drawer_icon <- new_workbench_icon(type = "WBDRAWER")
#' plot(drawer_icon)
#'
#' @export
new_workbench_icon <- function(type = c(
  "WBTOOL", "WBPROJECT", "WBDRAWER",
  "WBDISK", "WBGARBAGE", "WBDEVICE",
  "WBKICK", "WBAPPICON"
),
image = NULL,
selected_image = NULL,
...) {
  type <- match.arg(type)
  
  template_map <- c(
    WBTOOL    = "tool.info",
    WBPROJECT = "project.info",
    WBDRAWER  = "drawer.info",
    WBDISK    = "disk.info",
    WBGARBAGE = "garbage.info",
    WBDEVICE  = "disk.info",
    WBKICK    = "disk.info",
    WBAPPICON = "tool.info"
  )
  
  if (is.null(image)) {
    tpl_path <- system.file("example-files", "icons", template_map[[type]], package = "amigasuite")
    if (!nzchar(tpl_path) || !file.exists(tpl_path)) {
      stop(sprintf("Default icon template '%s' not found.", template_map[[type]]), call. = FALSE)
    }
    tpl <- read_amiga_raw(tpl_path)
    image <- as_amiga_bitmap(tpl, which = "normal")
    
    if (is.null(selected_image) && as.numeric(tpl$Gadget$SelectRenderPtr) != 0) {
      selected_image <- tpl$SecondImageData
    }
  }
  
  as_workbench_icon(
    x = image,
    selected_image = selected_image,
    type = type,
    ...
  )
}