# Fixture tests/testthat/fixtures/beeater.rda is derived (resized to 320x256)
# from Wikimedia Commons "White-fronted bee-eater (Merops bullockoides) Namibia.jpg" (CC BY-SA 4.0).

load_beeeater <- function() {
  fx <- testthat::test_path("fixtures", "beeater.rda")
  testthat::skip_if_not(file.exists(fx), "Fixture beeater.rda not available")
  env <- new.env(parent = emptyenv())
  load(fx, envir = env)
  mat <- as.matrix(env$beeeater)
  mat[] <- substr(mat, 1L, 7L)
  grDevices::as.raster(mat)
}

hash_obj <- function(x) {
  tf <- tempfile()
  on.exit(unlink(tf), add = TRUE)
  con <- file(tf, open = "wb")
  writeLines(as.character(unlist(x, use.names = TRUE)), con = con, sep = "\n")
  close(con)
  unname(tools::md5sum(tf))
}

inspect_bitmap <- function(bmp, label = "") {
  if (!identical(Sys.getenv("AMIGASUITE_INSPECT"), "MANUAL") || !interactive()) {
    return(invisible(NULL))
  }
  plot(grDevices::as.raster(bmp))
  if (nzchar(label)) graphics::title(main = label)
  ans <- readline(sprintf("[%s] Approve image? (y/n): ", label))
  testthat::expect_true(
    tolower(trimws(ans)) %in% c("", "y", "yes"),
    info = sprintf("Manual visual inspection rejected: %s", label)
  )
}

test_that("as_amiga_bitmap snapshots pixel output across all modes and color metrics", {
  beeeater <- load_beeeater()
  crop64 <- beeeater
  
  extract_crop <- function(bmp) {
    rst <- as.matrix(grDevices::as.raster(bmp))
    list(
      bg   = rst[1:4, 1:4],
      bird = rst[30:33, 30:33],
      pal  = attr(bmp, "palette", exact = TRUE)
    )
  }
  
  res <- list()
  for (m in c("indexed", "ehb", "ham6", "ham8", "direct")) {
    for (met in c("lab", "sqrt-rgb", "rgb")) {
      bmp <- as_amiga_bitmap(crop64, mode = m, metric = met)
      inspect_bitmap(bmp, paste(m, met))
      expect_s3_class(bmp, "amiga_bitmap")
      expect_identical(dim(bmp), c(256L, 320L))
      if (m %in% c("ham6", "ham8")) {
        expect_type(attr(bmp, "palette", exact = TRUE), "character")
      }
      if (m == "direct") expect_null(attr(bmp, "palette", exact = TRUE))
      res[[paste(m, met, sep = "_")]] <- extract_crop(bmp)
    }
  }
  sub_hashes <- vapply(res, hash_obj, character(1))
  expect_snapshot_value(sub_hashes, style = "deparse")
  
  # Verify full 320x256 dimensions on a single HAM6 pass
  bmp_full <- as_amiga_bitmap(beeeater, mode = "ham6", metric = "sqrt-rgb")
  inspect_bitmap(bmp_full, paste(m, "ham6"))
  
  expect_identical(dim(bmp_full), c(256L, 320L))
})

test_that("as_amiga_bitmap snapshots quantisers, weight_power, and dithering kernels", {
  beeeater <- load_beeeater()
  crop <- beeeater
  res2 <- list()
  
  # 1. All quantiser algorithms + weight_power settings
  for (q in c("auto", "median-cut", "kmeans", "ham-kmeans")) {
    for (wp in c(0, 0.5)) {
      bmp <- as_amiga_bitmap(crop, mode = "indexed", depth = 4L, quantiser = q, weight_power = wp)
      inspect_bitmap(bmp, paste(q, wp))
      
      rst <- as.matrix(grDevices::as.raster(bmp))
      res2[[paste("quant", q, wp, sep = "_")]] <- list(
        pixels = rst[1:4, 1:4],
        pal    = attr(bmp, "palette", exact = TRUE)
      )
    }
  }
  
  # 2. All 9 error-diffusion dithering kernels
  kernels <- c(
    "none", "floyd-steinberg", "jjn", "stucki",
    "atkinson", "burkes", "sierra", "two-row-sierra", "sierra-lite"
  )
  for (k in kernels) {
    bmp_d <- as_amiga_bitmap(crop, mode = "indexed", depth = 3L, dither = k)
    inspect_bitmap(bmp_d, k)
    rst_d <- as.matrix(grDevices::as.raster(bmp_d))
    res2[[paste("dither", k, sep = "_")]] <- rst_d[1:6, 1:6]
  }
  
  expect_snapshot_value(hash_obj(res2))
})

test_that("as_amiga_bitmap handles custom palettes, alpha flattening, rescaling, and planar layouts", {
  beeeater <- load_beeeater()
  crop <- beeeater
  res3 <- list()
  
  # Custom palette & exact few-color fast path
  pal4 <- c("#000000", "#FFFFFF", "#FF0000", "#00FF00")
  bmp_custom <- as_amiga_bitmap(crop, mode = "indexed", depth = 2L, palette = pal4)
  inspect_bitmap(bmp_custom, "custom")
  
  expect_identical(attr(bmp_custom, "palette", exact = TRUE), pal4)
  res3$custom <- as.matrix(grDevices::as.raster(bmp_custom))[1:4, 1:4]
  
  # Semi-transparent RGBA flattening against background
  rgba_mat <- matrix(c("#FF000080", "#00FF0080", "#0000FF80", "#FFFFFF00"), nrow = 2L, ncol = 2L)
  bmp_alpha <- as_amiga_bitmap(rgba_mat, mode = "direct", background = "#0000FF")
  res3$alpha <- as.matrix(grDevices::as.raster(bmp_alpha))
  
  expect_snapshot_value(hash_obj(res3))
  
  # Aspect-ratio rescaling
  bmp_scaled <- as_amiga_bitmap(crop, mode = "indexed", depth = 4L, pixel_aspect = 2.0, rescale = TRUE)
  inspect_bitmap(bmp_scaled, "aspect")
  expect_identical(dim(bmp_scaled), c(128L, 320L))
  
  # Planar round-trip across sequential, interleaved, and sprite layouts
  for (lay in c("sequential", "interleaved", "sprite")) {
    w <- if (lay == "sprite") 16L else 32L
    m <- matrix(sample(0:3, 16L * w, replace = TRUE), nrow = 16L, ncol = w)
    raw_planes <- amigasuite:::cpp_encode_planar(m, depth = 2L, layout = lay, plane_pick = 0L)
    decoded <- amigasuite:::cpp_decode_planar(raw_planes, width = w, height = 16L, depth = 2L, layout = lay, plane_pick = 0L, plane_on_off = 0L)
    expect_identical(decoded, m)
  }
  
  # Input validation errors
  expect_error(quantise_palette(crop, colour_bits = 16L), "colour_bits")
  expect_error(quantise_palette(crop, weight_power = 1.5), "weight_power")
  expect_error(as_amiga_bitmap(crop, palette = "not-a-hex"), "invalid color name")
})

test_that("quantise_palette covers exact fast-path and quantiser options", {
  few_cols <- matrix(c("#FF0000", "#00FF00", "#0000FF", "#FFFF00"), nrow = 2L, ncol = 2L)
  pal_exact <- quantise_palette(few_cols, n_colours = 16L)
  expect_length(pal_exact, 4L)
  expect_setequal(pal_exact, c("#FF0000", "#00FF00", "#0000FF", "#FFFF00"))
  
  grad <- outer(0:15, 0:15, function(r, g) sprintf("#%02X%02X88", r * 17L, g * 17L))
  pal_mc <- quantise_palette(grad, n_colours = 8L, quantiser = "median-cut", metric = "sqrt-rgb")
  pal_km <- quantise_palette(grad, n_colours = 8L, quantiser = "kmeans", metric = "lab", weight_power = 0.5)
  expect_length(pal_mc, 8L)
  expect_length(pal_km, 8L)
})
