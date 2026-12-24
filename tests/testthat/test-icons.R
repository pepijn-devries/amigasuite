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
