# local_montage_images(): 8 x 10 px images, pixel size 0.1 um,
# value at (row r, col c) = base + offset + (r - 1) * 10 + (c - 1).

regions <- function(m) {
  p <- get_panels(m)
  p[, c("channel", "view", "condition", "px_xmin", "px_xmax", "px_ymin", "px_ymax")]
}

at <- function(x, y, ...) tibble::tibble(file = c("ctrl.tif", "ko.tif"), x = x, y = y, ...)

test_that("crops have one size and positions per image", {
  d <- montage_data(local_montage_images())

  # 0.4 um = 4 px, centered on the image center (5, 4)
  m <- tidymontage(mark_crop(d, "crop", width = 0.4, at = at(5, 4)), x = condition, y = channel)
  r <- regions(add_crop(m))
  expect_equal(unique(r$view), "crop")
  expect_equal(unique(r$px_xmin), 4)
  expect_equal(unique(r$px_xmax), 7)
  expect_equal(unique(r$px_ymin), 3)
  expect_equal(unique(r$px_ymax), 6)

  # pixel sizes, centers in pixels (0-based, as in Fiji), one per image
  m <- tidymontage(mark_crop(d, "cell", width = 4, height = 2, units = "px", at = at(c(2, 6), 2)),
                   x = condition, y = channel)
  r <- regions(add_crop(m))
  expect_equal(unique(r$view), "cell")
  expect_equal(r$px_xmin[r$condition == "ctrl"], c(1, 1))
  expect_equal(r$px_xmin[r$condition == "ko"], c(5, 5))
  expect_equal(unique(r$px_ymin), 2)
  expect_equal(unique(r$px_ymax), 3)
})

test_that("add_crop() overrides size and angle for all images", {
  d <- montage_data(local_montage_images()) |>
    mark_crop("crop", width = 0.6, height = 0.4, at = at(5, 4))
  m <- tidymontage(d, x = condition, y = channel)
  r <- regions(add_crop(m, width = 0.3))
  # a side not given keeps the data's size
  expect_equal(unique(r$px_xmax - r$px_xmin + 1), 3)
  expect_equal(unique(r$px_ymax - r$px_ymin + 1), 4)
  r <- regions(add_crop(m, width = 4, height = 4, units = "px"))
  expect_equal(unique(r$px_xmax - r$px_xmin + 1), 4)
  p <- get_panels(add_crop(m, angle = 30))
  expect_equal(unique(p$angle), 30)
})

test_that("crops show the right pixels and keep the full-image display range", {
  d <- test_data(crop = 0.4)
  m <- tidymontage(d) |>
    adjust_colors(C1 = "#FF0000") |>
    add_crop() |> adjust_layout(x = condition, y = channel)
  b <- montage_build(m, dpi = 72)
  expect_equal(dim(b$rasters[[1]]), c(4, 4))
  # range from the full images: C1 values 0..79 (ctrl) and 100..179 (ko)
  expect_equal(b$panels$display_max[1], stats::quantile(c(0:79, 100:179), 0.999, names = FALSE))

  v <- as.numeric(unclass(b$rasters[[1]])) + 2^32 * (unclass(b$rasters[[1]]) < 0)
  red <- matrix(v %% 256, 4, 4, byrow = TRUE)
  lo <- b$panels$display_min[1]
  hi <- b$panels$display_max[1]
  # top-left of the crop is pixel (row 3, col 4) with value 23
  expect_equal(red[1, 1], round((23 - lo) / (hi - lo) * 255))
})

test_that("regions beyond the image are an error", {
  d <- montage_data(local_montage_images())
  expect_error(mark_crop(d, "crop", width = 0.4, at = at(0, 8)), "reaches beyond the image")
  expect_error(mark_crop(d, "crop", width = 2, at = at(5, 4)), "larger than the image")
  # within half a pixel, the region is moved inside
  m <- tidymontage(mark_crop(d, "crop", width = 0.4, height = 0.3, at = at(1.6, 4)), x = condition, y = channel)
  expect_equal(unique(regions(add_crop(m))$px_xmin), 1)
  # an override can push a region out
  m <- tidymontage(mark_crop(d, "crop", width = 0.4, at = at(2, 4)), x = condition, y = channel)
  expect_error(get_panels(add_crop(m, width = 0.6)), "reaches beyond the image")

  images <- example_images() # fake images without pixel size
  files <- data_files(images)
  expect_error(
    mark_crop(montage_data(images), "crop", width = 1, at = tibble::tibble(file = files$file, x = 2, y = 2)),
    "no known pixel size"
  )
})

test_that("add_crop() and add_zoom() find their regions in the data", {
  d <- test_data(crop = 0.6, zooms = list(a = 0.2, b = 0.2))
  m <- tidymontage(d)
  expect_snapshot(error = TRUE, {
    add_crop(tidymontage(montage_data(local_montage_images())))
    add_crop(m, "cell")
    add_zoom(m)
    add_zoom(m, "c")
    add_zoom(add_zoom(m, "a"), "a")
    add_crop(m, width = -1)
    add_crop(m, units = "mm")
    add_crop(m, angle = "a")
    add_zoom(m, "a", box = "some")
    add_zoom(m, "a", label = 1)
  })
})

test_that("a second crop replaces the first", {
  m <- tidymontage(test_data(crop = 0.6)) |>
    add_crop(width = 0.4) |>
    add_crop() |> adjust_layout(x = condition, y = channel)
  expect_equal(unique(regions(m)$px_xmax - regions(m)$px_xmin), 5)
})

test_that("zooms are views that are placed automatically, mapped or chosen", {
  m <- tidymontage(test_data(crop = 0.6, zooms = 0.2)) |>
    add_crop() |>
    add_zoom()
  p <- get_panels(adjust_layout(m, x = condition, y = channel))
  expect_equal(p$view[p$row == 1], c("crop", "zoom", "crop", "zoom"))

  p <- get_panels(adjust_layout(m, x = c(condition, view), y = channel))
  expect_equal(p$view[p$row == 1], c("crop", "zoom", "crop", "zoom"))
  zoom <- p[p$view == "zoom", ]
  expect_equal(unique(zoom$px_xmax - zoom$px_xmin), 1)

  p <- get_panels(adjust_layout(m, x = condition, y = channel, view = "zoom"))
  expect_equal(unique(p$view), "zoom")
})

test_that("zoom boxes mark the region on the main panels", {
  space <- function(m) {
    sp <- montage_spec(m)
    montage_layout_space(m, sp, montage_views(sp), call = NULL)
  }
  # the full images are 10 x 8 px, so the zoom needs the same shape: 5 x 4 px
  d <- test_data(zooms = list(width = 0.5, height = 0.4))
  m <- tidymontage(d) |>
    add_merge(C1, C2) |>
    add_zoom() |> adjust_layout(x = c(view, condition), y = channel)
  s <- space(m)
  # one box per main panel: 2 conditions x 3 channels
  expect_equal(nrow(s$boxes), 6)
  # zoom region: x 3..7, y 3..6 of a 10 x 8 px image
  p <- s$panels[s$panels$view == "full", ][1, ]
  w <- p$xmax - p$xmin
  h <- p$ymax - p$ymin
  expect_equal(s$boxes$xmin[1], p$xmin + 2 / 10 * w)
  expect_equal(s$boxes$xmax[1], p$xmin + 7 / 10 * w)
  expect_equal(s$boxes$ymin[1], p$ymin + 2 / 8 * h)
  expect_equal(s$boxes$ymax[1], p$ymin + 6 / 8 * h)

  m_merge <- tidymontage(d) |>
    add_merge(C1, C2) |>
    add_zoom(box = "merge") |> adjust_layout(x = c(view, condition), y = channel)
  expect_equal(nrow(space(m_merge)$boxes), 2)

  m_none <- tidymontage(d) |>
    add_zoom(box = "none") |> adjust_layout(x = c(view, condition), y = channel)
  expect_null(space(m_none)$boxes)
})

test_that("zooms reaching beyond the crop are an error", {
  d <- montage_data(local_montage_images()) |>
    mark_crop("crop", width = 0.4, at = at(3, 4))
  expect_error(mark_zoom(d, "zoom", width = 0.2, at = at(9, 4)), "reaches beyond the crop")
  # also when only partly outside
  expect_error(mark_zoom(d, "zoom", width = 0.2, at = at(4.5, 4)), "reaches beyond the crop")
  # and when the crop is marked later
  z <- mark_zoom(montage_data(local_montage_images()), "zoom", width = 0.2, at = at(9, 4))
  expect_error(mark_crop(z, "crop", width = 0.4, at = at(3, 4)), "reaches beyond the crop")
  # or made smaller in the figure, also with box = "none"
  d <- mark_zoom(d, "zoom", width = 0.2, at = at(4, 4))
  m <- tidymontage(d, x = c(view, condition), y = channel) |>
    add_crop(width = 0.2) |>
    add_zoom(box = "none")
  expect_error(get_panels(m), "reaches beyond the crop")
})

test_that("zooms within a rotated crop pass, rotated ones sticking out fail", {
  d <- montage_data(local_montage_images()) |>
    mark_crop("crop", width = 0.4, at = at(5, 4, angle = 30))
  m <- tidymontage(mark_zoom(d, "zoom", width = 0.2, at = at(5, 4)), x = c(view, condition), y = channel) |>
    add_crop() |>
    add_zoom()
  expect_no_error(get_panels(m))
  expect_error(
    mark_zoom(d, "zoom", width = 0.38, at = at(5, 4, angle = 75), follow_crop = FALSE),
    "reaches beyond"
  )
})

test_that("crops and zooms of different shapes line up in rows and columns", {
  # views on columns: each column has its width, all rows one height
  m <- tidymontage(test_data(crop = list(width = 0.6, height = 0.4), zooms = 0.2)) |>
    add_crop() |>
    add_zoom() |> adjust_layout(x = c(view, condition), y = channel)
  p <- get_panels(m)
  w <- p$xmax - p$xmin
  h <- p$ymax - p$ymin
  expect_equal(unique(round(h, 6)), round(h[1], 6))
  expect_equal(w[p$view == "crop"][1] / w[p$view == "zoom"][1], 1.5)
  # views on rows: each row has its height, all columns one width
  p <- get_panels(adjust_layout(m, x = condition, y = c(view, channel)))
  w <- p$xmax - p$xmin
  h <- p$ymax - p$ymin
  expect_equal(unique(round(w, 6)), round(w[1], 6))
  expect_equal(h[p$view == "crop"][1] / h[p$view == "zoom"][1], 2 / 3)
})

test_that("crop and zoom steps print as calls", {
  m <- tidymontage(test_data(crop = 0.6, zooms = 0.2)) |>
    add_crop(width = 0.4, angle = 0) |>
    add_zoom("zoom", width = 8, height = 6, units = "px", box = "merge")
  expect_equal(format(m$steps[[1]]), 'add_crop("crop", width = 0.4, angle = 0)')
  expect_equal(format(m$steps[[2]]), 'add_zoom("zoom", width = 8, height = 6, units = "px", box = "merge")')
})

test_that("crops and zooms render consistently", {
  skip_on_cran()
  skip_if_not_installed("vdiffr")
  d <- test_data(crop = list(width = 0.6, center = c(0.4, 0.5)), zooms = list(width = 0.2, center = c(0.45, 0.5)))
  m <- tidymontage(d) |>
    adjust_exposure(min = 0, max = "p100") |>
    add_merge(C1, C2) |>
    add_crop() |>
    add_zoom() |> adjust_layout(x = c(view, condition), y = channel)
  vdiffr::expect_doppelganger("crop and zoom", drawing(m))
})

test_that("several zooms are numbered in the order they are added", {
  zooms <- list(
    `zoom 1` = list(width = 4, height = 3.2, center = c(0.3, 0.3), units = "px"),
    `zoom 2` = list(width = 4, height = 3.2, center = c(0.7, 0.6), units = "px")
  )
  m <- tidymontage(test_data(zooms = zooms), x = c(condition, view), channel = "C1") |>
    add_zoom("zoom 1") |>
    add_zoom("zoom 2", box = "none")
  s <- montage_layout_space(m, call = NULL)
  expect_equal(unique(s$panels$view), c("full", "zoom 1", "zoom 2"))
  # numbers in the boxes (only zoom 1 has boxes) and in the zoom panels
  expect_equal(unique(s$boxes$label), "1")
  zl <- s$zoom_labels
  expect_equal(zl$label, ifelse(s$panels$view[s$panels$view != "full"] == "zoom 1", "1", "2"))
  zp <- s$panels[s$panels$view != "full", ]
  expect_equal(c(zl$x, zl$y), c(zp$xmin, zp$ymin))
  el <- montage_elements(m)
  expect_true(all(c("zoom-box-label-1", "zoom-label-1") %in% names(el)))
  # white text on a black square
  expect_equal(el[["zoom-label-1"]]$gp$col, "white")
  expect_equal(el[["zoom-label-1"]]$gp$fontsize, 7)
  expect_equal(el[["zoom-label-1-square"]]$gp$fill, "black")
  # the box is drawn over the squares in it
  expect_gt(match("zoom-boxes", names(el)), match("zoom-box-label-1", names(el)))

  # the order of add_zoom() counts, not the data's
  m2 <- tidymontage(test_data(zooms = zooms), x = c(condition, view), channel = "C1") |>
    add_zoom("zoom 2") |>
    add_zoom("zoom 1")
  s <- montage_layout_space(m2, call = NULL)
  expect_equal(unique(s$boxes$label[!is.na(s$boxes$label)]), c("1", "2"))

  # one zoom: no number
  one <- tidymontage(test_data(zooms = zooms["zoom 1"]), x = c(condition, view), channel = "C1") |>
    add_zoom()
  s <- montage_layout_space(one, call = NULL)
  expect_null(s$zoom_labels)
  expect_true(all(is.na(s$boxes$label)))
})

test_that("zoom labels can be set", {
  zooms <- list(
    spine = list(width = 4, height = 3.2, units = "px"),
    head = list(width = 4, height = 3.2, center = c(0.7, 0.6), units = "px")
  )
  m <- tidymontage(test_data(zooms = zooms), x = c(condition, view), channel = "C1") |>
    add_zoom("spine", label = "a") |>
    add_zoom("head", label = NA)
  s <- montage_layout_space(m, call = NULL)
  expect_equal(unique(s$panels$view), c("full", "spine", "head"))
  expect_equal(unique(s$zoom_labels$label), "a")
  expect_equal(sort(unique(s$boxes$label), na.last = TRUE), c("a", NA))
  expect_match(format(m$steps[[1]]), '"spine", label = "a"', fixed = TRUE)
  expect_match(format(m$steps[[2]]), "label = NA", fixed = TRUE)
})
