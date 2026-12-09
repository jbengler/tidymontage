# Fake images: no files behind them, enough for layouts and formatting.
example_images <- function() {
  tibble::tibble(
    filepath = rep(c("ctrl.tif", "ko.tif"), each = 2),
    channel = rep(c("DAPI", "GFP"), times = 2),
    condition = rep(c("ctrl", "ko"), each = 2),
    img = new_img(lapply(1:4, function(i) img_source("fake.tif", page = i, size_x = 5L, size_y = 4L)))
  )
}

# Real images on disk: two conditions x two channels, 8 x 10 pixels.
# Pixel values: channel 1 = 0..79 (ctrl) or 100..179 (ko); channel 2 = 1000 + same.
local_montage_images <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  for (cond in c("ctrl", "ko")) {
    offset <- if (cond == "ctrl") 0L else 100L
    planes <- lapply(c(0L, 1000L), function(base) {
      matrix(base + offset + 0:79, 8, 10, byrow = TRUE)
    })
    desc <- "ImageJ=1.54p\nimages=2\nchannels=2\nhyperstack=true\nunit=micron\n"
    write_test_tiff(
      file.path(dir, paste0(cond, ".tif")), planes,
      tags = c(
        list(list(270, 2, desc), list(282, 5, 10), list(283, 5, 10)),
        ij_private_tags(luts = list(test_lut(c(255, 0, 255)), test_lut(c(0, 255, 0))), endian = "little")
      )
    )
  }
  images <- read_images(dir)
  images$condition <- sub("\\.tif$", "", basename(images$filepath))
  images
}

# Red, green and blue matrices of a nativeRaster.
unpack_rgb <- function(r) {
  v <- as.numeric(unclass(r)) + 2^32 * (unclass(r) < 0)
  list(
    red = matrix(v %% 256, nrow(r), byrow = TRUE),
    green = matrix((v %/% 256) %% 256, nrow(r), byrow = TRUE),
    blue = matrix((v %/% 65536) %% 256, nrow(r), byrow = TRUE)
  )
}


# A function that draws a montage, for vdiffr snapshots.
drawing <- function(montage) {
  force(montage)
  function() print(montage)
}

# The drawn elements of a montage, by name.
montage_elements <- function(montage, dpi = 72) {
  grob <- montage_grob(montage_build(montage, dpi = dpi))
  stats::setNames(grob$children, vapply(grob$children, function(g) g$name, character(1)))
}

# Montage data of the local test images (two files, 10 x 8 px of 0.1 um)
# with regions marked at the same relative center on every image. `crop`
# and each zoom are a width (um) or a list(width, height, center (relative),
# units, angle, follow_crop); `zooms` is one zoom or a named list of them.
test_data <- function(crop = NULL, zooms = NULL, arrows = NULL, images = NULL, env = parent.frame()) {
  images <- images %||% local_montage_images(env)
  d <- montage_data(images)
  if (!is.null(crop)) d <- mark_test_region(d, "crop", "crop", crop)
  if (is.numeric(zooms) || (is.list(zooms) && !is.null(zooms$width))) zooms <- list(zoom = zooms)
  for (nm in names(zooms)) d <- mark_test_region(d, "zoom", nm, zooms[[nm]])
  if (!is.null(arrows)) d <- mark_arrows(d, "arrows", arrows)
  d
}

mark_test_region <- function(d, type, name, spec) {
  if (is.numeric(spec)) spec <- list(width = spec)
  f <- data_files(d$images)
  center <- spec$center %||% c(0.5, 0.5)
  at <- tibble::tibble(file = f$file, x = center[1] * f$size_x, y = center[2] * f$size_y)
  if (!is.null(spec$angle)) at$angle <- rep_len(spec$angle, nrow(at))
  args <- list(d, name, width = spec$width, height = spec$height %||% spec$width, at = at,
               units = spec$units %||% "um")
  if (type == "zoom") {
    args$follow_crop <- spec$follow_crop %||% is.null(spec$angle)
    do.call(mark_zoom, args)
  } else {
    do.call(mark_crop, args)
  }
}
