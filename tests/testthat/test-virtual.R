test_that("read_amiga_raw and write_amiga_raw work with adfExplorer virtual_path and adf_file_con", {
  skip_if_not_installed("adfExplorer")
  
  adf_file <- tempfile(fileext = ".adf")
  on.exit(unlink(adf_file), add = TRUE)
  
  # Create a formatted OFS floppy disk image and populate directories
  disk <- adfExplorer::create_adf_device(adf_file, write_protected = FALSE)
  on.exit(close(disk), add = TRUE)
  adfExplorer::prepare_adf_device(disk, name = "AmigaSuiteTest")
  adfExplorer::make_adf_dir(disk, "DEVS")
  
  # Copy example files onto the virtual disk
  mod_src <- system.file("example-files", "mod.intro", package = "amigasuite")
  cfg_src <- system.file("example-files", "system-configuration", package = "amigasuite")
  ico_src <- system.file("example-files", "icons", "disk.info", package = "amigasuite")
  
  adfExplorer::copy_adf_entry(mod_src, adfExplorer::virtual_path(disk, "mod.intro"))
  adfExplorer::copy_adf_entry(cfg_src, adfExplorer::virtual_path(disk, "DEVS/system-configuration"))
  adfExplorer::copy_adf_entry(ico_src, adfExplorer::virtual_path(disk, "Disk.info"))
  
  # 1. Read via virtual_path with automatic format guessing
  vp_mod <- adfExplorer::virtual_path(disk, "mod.intro")
  mod <- read_amiga_raw(vp_mod)
  expect_s3_class(mod, "amiga_tracker_module")
  expect_identical(attr(mod, "file_type"), "tracker-module")
  expect_type(attr(mod, "source_path"), "character")
  expect_true(grepl("mod\\.intro$", attr(mod, "source_path")))
  
  vp_cfg <- adfExplorer::virtual_path(disk, "DEVS/system-configuration")
  cfg <- read_amiga_raw(vp_cfg)
  expect_s3_class(cfg, "amiga_system_configuration")
  expect_identical(attr(cfg, "file_type"), "system-configuration")
  
  vp_ico <- adfExplorer::virtual_path(disk, "Disk.info")
  ico <- read_amiga_raw(vp_ico)
  expect_s3_class(ico, "amiga_workbench_icon")
  expect_identical(attr(ico, "file_type"), "workbench-icon")
  
  # 2. Read via an open adf_file_con connection
  con <- adfExplorer::adf_file_con(vp_cfg, writable = FALSE)
  cfg_con <- read_amiga_raw(con, file_type = "system-configuration")
  close(con)
  expect_identical(as.raw(cfg_con), as.raw(cfg))
  
  # 3. Edit and write back to a new virtual_path on the ADF image
  cfg$PrinterFilename <- "virtual-prt"
  vp_out <- adfExplorer::virtual_path(disk, "DEVS/system-configuration.new")
  res_path <- write_amiga_raw(cfg, vp_out)
  expect_s3_class(res_path, "virtual_path")
  
  cfg_reloaded <- read_amiga_raw(vp_out)
  expect_identical(as.character(cfg_reloaded$PrinterFilename), "virtual-prt")
})
