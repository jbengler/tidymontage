# local_montage_images(): 10 x 8 pixels, value = 10 * y + x (0-based pixels),
# a linear ramp, so bilinear interpolation gives exact values.

rot_space <- function(m) montage_layout_space(m, call = NULL)
ramp <- matrix(0:79, 8, 10, byrow = TRUE)
at <- function(x, y, ...) tibble::tibble(file = c("ctrl.tif", "ko.tif"), x = x, y = y, ...)

crop_montage <- function(width, angle = 0, ..., x = condition, env = parent.frame()) {
  d <- montage_data(local_montage_images(env)) |>
    mark_crop("crop", width = width, ..., units = "px", at = at(5, 4, angle = angle))
  tidymontage(d, x = {{ x }}, channel = "C1") |> add_crop()
}

test_that("rotated regions sample the image along the rotated grid", {
  m <- crop_montage(4, angle = 30)
  p <- rot_space(m)$panels
  expect_equal(p$.angle, c(30, 30))
  out <- panel_pixels(ramp, p, 1)
  expect_equal(dim(out), c(4, 4))
  # output pixel (row j, column i) comes from c + u * e1 + v * e2
  a <- 30 * pi / 180
  u <- (1:4 - 0.5) - 2
  v <- (1:4 - 0.5) - 2
  expected <- outer(v, u, function(v, u) {
    x <- 5 + u * cos(a) + v * sin(a)
    y <- 4 - u * sin(a) + v * cos(a)
    10 * (y - 0.5) + (x - 0.5)
  })
  expect_equal(out, expected)
  # along the panel's x axis, the image is followed 30 degrees counterclockwise:
  # x increases by cos(a), y decreases by sin(a) per pixel
  expect_equal(out[1, 2] - out[1, 1], cos(a) - 10 * sin(a))
})

test_that("a quarter turn rotates the pixels exactly", {
  p <- rot_space(crop_montage(4, angle = 90))$panels
  block <- ramp[3:6, 4:7]
  # the panel's x axis points up the image, its y axis to the right
  expect_equal(panel_pixels(ramp, p, 1), t(block)[, 4:1])
})

test_that("upright regions are unchanged", {
  m <- crop_montage(4)
  p <- rot_space(m)$panels
  expect_equal(p$.angle, c(0, 0))
  expect_equal(panel_pixels(ramp, p, 1), ramp[3:6, 4:7])
  expect_equal(get_panels(m)$angle, c(0, 0))
})

test_that("angles can differ per image and must keep the region inside", {
  d <- montage_data(local_montage_images()) |>
    mark_crop("crop", width = 4, units = "px", at = at(5, 4, angle = c(20, -45)))
  m <- tidymontage(d, x = condition, channel = "C1") |> add_crop()
  expect_equal(get_panels(m)$angle, c(20, 315))

  # corners of a 6 x 6 region at 45 degrees reach beyond the 10 x 8 image
  expect_error(crop_montage(6, angle = 45), "rotated by 45 degrees, reaches beyond the image")
})

test_that("zooms rotate with the crop on images where they have no angle", {
  d <- montage_data(local_montage_images()) |>
    mark_crop("crop", width = 6, height = 4, units = "px", at = at(5, 4, angle = 10)) |>
    mark_zoom("follows", width = 3, height = 2, units = "px", at = at(5, 4)) |>
    mark_zoom("own", width = 3, height = 2, units = "px", at = at(5, 4, angle = 0)) |>
    mark_zoom("mixed", width = 3, height = 2, units = "px", at = at(5, 4, angle = c(NA, 0)))
  base <- tidymontage(d, x = c(condition, view), channel = "C1") |> add_crop()
  s <- rot_space(add_zoom(base, "follows"))
  expect_equal(unique(s$panels$.angle), 10)
  # the box sits square in the crop panel
  b <- s$boxes[1, ]
  expect_equal(c(b$y1, b$x2, b$y3, b$x4), c(b$y2, b$x3, b$y4, b$x1))

  s <- rot_space(add_zoom(base, "own"))
  expect_equal(s$panels$.angle[s$panels$view == "own"], c(0, 0))
  # tilted by -10 degrees relative to the crop: the top edge falls to the right
  b <- s$boxes[1, ]
  expect_gt(b$y2, b$y1)
  expect_equal(atan2(b$y2 - b$y1, b$x2 - b$x1) * 180 / pi, 10)

  # per image: with the crop on the first, its own on the second
  s <- rot_space(add_zoom(base, "mixed"))
  expect_equal(s$panels$.angle[s$panels$view == "mixed"], c(10, 0))

  # an angle override of the crop rotates the zooms that rotate with it
  s <- rot_space(add_zoom(add_crop(base, angle = 0), "follows"))
  expect_equal(unique(s$panels$.angle), 0)
  # without the crop in the figure, they follow the data's crop
  s <- rot_space(add_zoom(tidymontage(d, x = c(condition, view), channel = "C1"), "follows"))
  expect_equal(s$panels$.angle[s$panels$view == "follows"], c(10, 10))
  # an override of the zoom's angle wins
  s <- rot_space(add_zoom(base, "follows", angle = 0))
  expect_equal(s$panels$.angle[s$panels$view == "follows"], c(0, 0))
})

test_that("arrowheads and previews follow rotated regions", {
  d <- montage_data(local_montage_images()) |>
    mark_crop("crop", width = 4, units = "px", at = at(5, 4, angle = 30)) |>
    mark_arrows("center", at = at(5, 4))
  m <- tidymontage(d, x = condition, channel = "C1") |>
    add_crop() |>
    add_arrows()
  s <- rot_space(m)
  p <- s$panels
  # the crop's center is the panel's center
  expect_equal(s$arrows$x, (p$xmin + p$xmax) / 2)
  expect_equal(s$arrows$y, (p$ymin + p$ymax) / 2)

  pv <- rot_space(preview_positions(m))$preview$rects
  expect_equal(pv$label, c("crop", "crop"))
  # outlined as a rotated square
  expect_false(isTRUE(all.equal(pv$y1, pv$y2)))
})

test_that("angles are validated", {
  d <- montage_data(local_montage_images())
  expect_error(mark_crop(d, "crop", width = 0.4, at = at(5, 4, angle = "a")), "must be numeric")
  m <- tidymontage(test_data(crop = 0.4, zooms = 0.2))
  expect_error(add_crop(m, angle = "a"), "single number")
  expect_error(add_zoom(m, angle = c(1, 2)), "single number")
  # arrows have no angle
  expect_error(mark_arrows(d, "a", at = at(5, 4, angle = 1)), "can't have the column")
})
