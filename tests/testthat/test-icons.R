test_that("workbench-icon handles DrawerData, DefaultTool, SecondImage, and ToolTypes", {
  icon_path <- \(x) system.file("example-files", "icons", x, package = "amigasuite")
  # Disk / drawer / garbage icons carry DrawerData (NewWindow + CurrentX + CurrentY)
  drw <- read_amiga_raw(icon_path("drawer.info"), "workbench-icon")
  expect_true(!is.null(drw$DrawerData))
  expect_identical(names(drw$DrawerData), c("NewWindow", "CurrentX", "CurrentY"))
  
  # Project / tool icons omit DrawerData, while project icons carry DefaultTool
  prj <- read_amiga_raw(icon_path("project.info"), "workbench-icon")
  expect_error(prj$DrawerData, "not found")
  if (as.numeric(prj$DefaultToolPtr) != 0) {
    expect_true(nzchar(as.character(prj$DefaultTool$Text)))
  } else {
    expect_error(prj$DefaultTool, "not found")
  }
  
  tl <- read_amiga_raw(icon_path("tool.info"), "workbench-icon")
  expect_error(tl$DrawerData, "not found")
  expect_error(tl$DefaultTool, "not found")
  
  # SecondImageData conditional decoding when Gadget$SelectRenderPtr is non-zero
  for (fn in c("disk.info", "drawer.info", "garbage.info", "project.info", "tool.info")) {
    ic <- read_amiga_raw(icon_path(fn), "workbench-icon")
    if (as.numeric(ic$Gadget$SelectRenderPtr) != 0) {
      img2 <- ic$SecondImageData
      expect_s3_class(img2, "amiga_bitmap")
      expect_identical(nrow(img2), as.integer(ic$SecondImage$Height))
      expect_identical(ncol(img2), as.integer(ic$SecondImage$Width))
    } else {
      expect_error(ic$SecondImageData, "not found")
    }
  }
})

test_that("as_workbench_icon creates single-image WBTOOL icon with metadata and round-trips cleanly", {
  pal <- c("#0055AA", "#FFFFFF", "#000000", "#FF8800")
  mat <- matrix(c(
    "#0055AA", "#000000", "#000000", "#0055AA",
    "#000000", "#FFFFFF", "#FF8800", "#000000",
    "#000000", "#FF8800", "#FFFFFF", "#000000",
    "#0055AA", "#000000", "#000000", "#0055AA"
  ), nrow = 4, ncol = 4, byrow = TRUE)
  
  bmp <- as_amiga_bitmap(mat, depth = 2L, palette = pal)
  icon <- as_workbench_icon(
    bmp,
    type = "WBTOOL",
    tool_types = c("DONOTWAIT", "FILETYPE=TEXT"),
    stack_size = 8192L,
    current_x = 120L,
    current_y = 45L
  )
  
  expect_s3_class(icon, "amiga_workbench_icon")
  expect_s3_class(icon, "amiga_raw")
  expect_identical(attr(icon, "file_type"), "workbench-icon")
  expect_equal(as.integer(icon$Magic), 0xE310L)
  expect_equal(as.character(icon$Type), "WBTOOL")
  expect_equal(as.integer(icon$StackSize), 8192L)
  expect_equal(as.integer(icon$CurrentX), 120L)
  expect_equal(as.integer(icon$CurrentY), 45L)
  
  # Write to disk and re-read via read_amiga_raw()
  tmp_info <- tempfile(fileext = ".info")
  on.exit(unlink(tmp_info), add = TRUE)
  write_amiga_raw(icon, tmp_info)
  
  reloaded <- read_amiga_raw(tmp_info)
  expect_identical(attr(reloaded, "file_type"), "workbench-icon")
  expect_equal(as.character(reloaded$Type), "WBTOOL")
  expect_equal(as.integer(reloaded$StackSize), 8192L)
  expect_equal(as.character(reloaded$FirstImageData), as.character(bmp))
})

test_that("as_workbench_icon supports WBDRAWER (DrawerData + OS 2.0+ DrawerData2) and WBPROJECT", {
  mat <- matrix(c("#0055AA", "#FFFFFF", "#FFFFFF", "#0055AA"), nrow = 2, ncol = 2)
  bmp <- as_amiga_bitmap(mat, depth = 1L)
  
  drawer <- as_workbench_icon(bmp, type = "WBDRAWER", revision = "OS2.x")
  expect_equal(as.character(drawer$Type), "WBDRAWER")
  expect_true(as.numeric(drawer$DrawerDataPtr) != 0)
  expect_equal(length(as.raw(drawer$DrawerData2)), 6L)
  
  drawer_os1 <- as_workbench_icon(bmp, type = "WBDRAWER", revision = "OS1.x")
  expect_error(drawer_os1$DrawerData2, "field not found")
  
  proj <- as_workbench_icon(bmp, type = "WBPROJECT", default_tool = "SYS:Utilities/MultiView")
  expect_equal(as.character(proj$Type), "WBPROJECT")
  expect_equal(as.character(proj$DefaultTool$Text), "SYS:Utilities/MultiView")
})

test_that("TWO_IMAGE_MODE returns SecondImageData when which = 'selected'", {
  pal <- c("#0055AA", "#FFFFFF")
  img1 <- as_amiga_bitmap(matrix(c(
    "#0055AA", "#0055AA",
    "#0055AA", "#FFFFFF"
  ), nrow = 2, ncol = 2, byrow = TRUE), depth = 1L, palette = pal)
  
  img2 <- as_amiga_bitmap(matrix(c(
    "#FFFFFF", "#FFFFFF",
    "#FFFFFF", "#0055AA"
  ), nrow = 2, ncol = 2, byrow = TRUE), depth = 1L, palette = pal)
  
  icon <- as_workbench_icon(img1, selected_image = img2, type = "WBTOOL")
  
  norm_bmp <- as_amiga_bitmap(icon, which = "normal")
  sel_bmp <- as_amiga_bitmap(icon, which = "selected")
  
  expect_equal(as.integer(norm_bmp), as.integer(img1))
  expect_equal(as.integer(sel_bmp), as.integer(img2))
  expect_equal(as.matrix(as.raster(icon, which = "selected")), as.matrix(as.raster(img2)))
})

test_that("BACKFILL_MODE flood-fills outer transparent pixels without touching enclosed interior 0s", {
  # Construct a 5x5 2-bitplane icon with a closed ring of colour 2 enclosing a centre 0:
  # 0 0 0 0 0
  # 0 2 2 2 0
  # 0 2 0 2 0   <-- centre (3, 3) is 0, enclosed by 2s
  # 0 2 2 2 0
  # 0 0 0 0 0
  idx_mat <- matrix(0L, nrow = 5, ncol = 5)
  idx_mat[2:4, 2:4] <- 2L
  idx_mat[3L, 3L] <- 0L
  
  pal <- c("#0055AA", "#FFFFFF", "#000000", "#FF8800")
  bmp <- new_amiga_bitmap(idx_mat, depth = 2L, mode = "indexed", palette = pal)
  icon <- as_workbench_icon(bmp, type = "WBTOOL")
  
  # Set Gadget$Flags to BACKFILL_MODE (0x0001) | IMAGE_MODE (0x0004) = 0x0005
  icon$Gadget$Flags <- 5L
  
  sel_bmp <- as_amiga_bitmap(icon, which = "selected")
  sel_mat <- matrix(as.integer(sel_bmp), nrow = 5, ncol = 5)
  
  # Outer border 0s must be filled with pen 1
  expect_true(all(sel_mat[1L, ] == 1L))
  expect_true(all(sel_mat[5L, ] == 1L))
  expect_true(all(sel_mat[, 1L] == 1L))
  expect_true(all(sel_mat[, 5L] == 1L))
  
  # Ring of 2s remains intact
  expect_equal(sel_mat[2L, 2:4], c(2L, 2L, 2L))
  expect_equal(sel_mat[4L, 2:4], c(2L, 2L, 2L))
  expect_equal(sel_mat[3L, c(2L, 4L)], c(2L, 2L))
  
  # Enclosed centre pixel (3, 3) remains transparent (0)
  expect_equal(sel_mat[3L, 3L], 0L)
})

test_that("Complement mode inverts colour indices when neither TWO_IMAGE_MODE nor BACKFILL_MODE is set", {
  pal <- c("#0055AA", "#FFFFFF", "#000000", "#FF8800")
  idx_mat <- matrix(c(0L, 1L, 2L, 3L), nrow = 2, ncol = 2, byrow = TRUE)
  bmp <- new_amiga_bitmap(idx_mat, depth = 2L, mode = "indexed", palette = pal)
  
  icon <- as_workbench_icon(bmp, type = "WBTOOL")
  # Ensure Gadget$Flags has neither 0x0001 nor 0x0002 set (IMAGE_MODE = 0x0004 only)
  icon$Gadget$Flags <- 4L
  
  sel_bmp <- as_amiga_bitmap(icon, which = "selected")
  expect_equal(as.integer(sel_bmp), c(3L, 1L, 2L, 0L))
  
  # Verify plot(icon, which = "selected") runs without error on off-screen device
  pdf(NULL)
  on.exit(dev.off(), add = TRUE)
  expect_invisible(plot(icon, which = "normal"))
  expect_invisible(plot(icon, which = "selected"))
})

test_that("new_workbench_icon loads bundled template artwork for each icon type", {
  icon_types <- c(
    "WBTOOL", "WBPROJECT", "WBDRAWER", "WBDISK",
    "WBGARBAGE", "WBDEVICE", "WBKICK", "WBAPPICON"
  )
  
  for (tp in icon_types) {
    ic <- new_workbench_icon(type = tp)
    expect_s3_class(ic, "amiga_workbench_icon")
    expect_s3_class(ic, "amiga_raw")
    expect_identical(attr(ic, "file_type"), "workbench-icon")
    expect_equal(as.character(ic$Type), tp)
    expect_s3_class(as_amiga_bitmap(ic, which = "normal"), "amiga_bitmap")
    expect_s3_class(as_amiga_bitmap(ic, which = "selected"), "amiga_bitmap")
  }
})

test_that("new_workbench_icon forwards '...' metadata and allows custom image overrides", {
  ic <- new_workbench_icon(
    type = "WBPROJECT",
    default_tool = "SYS:Utilities/MultiView",
    tool_types = c("DONOTWAIT", "PUBSCREEN=Workbench"),
    stack_size = 16384L,
    revision = "OS1.x"
  )
  
  expect_equal(as.character(ic$Type), "WBPROJECT")
  expect_equal(as.character(ic$DefaultTool$Text), "SYS:Utilities/MultiView")
  expect_equal(as.integer(ic$StackSize), 16384L)
  expect_error(ic$DrawerData2, "field not found")
  
  # Override template artwork with a custom 2x2 bitmap while keeping WBTOOL type
  custom_bmp <- as_amiga_bitmap(
    matrix(c("#0055AA", "#FFFFFF", "#FFFFFF", "#0055AA"), nrow = 2, ncol = 2),
    depth = 1L
  )
  custom_ic <- new_workbench_icon(type = "WBTOOL", image = custom_bmp)
  
  norm_bmp <- as_amiga_bitmap(custom_ic, which = "normal")
  expect_equal(dim(norm_bmp), c(2L, 2L))
  expect_equal(as.integer(custom_ic$Gadget$SelectRenderPtr), 0L)
  
  # Round-trip write and reload
  tmp_info <- tempfile(fileext = ".info")
  on.exit(unlink(tmp_info), add = TRUE)
  write_amiga_raw(ic, tmp_info)
  
  reloaded <- read_amiga_raw(tmp_info)
  expect_equal(as.character(reloaded$Type), "WBPROJECT")
  expect_equal(as.character(reloaded$DefaultTool$Text), "SYS:Utilities/MultiView")
  expect_equal(as.integer(reloaded$StackSize), 16384L)
})
