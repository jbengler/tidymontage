# local_montage_images(): 10 x 8 pixels of 0.1 um, two conditions x two channels.

test_that("blur_matrix() is a normalised Gaussian with repeated edges", {
  flat <- matrix(5, 8, 10)
  expect_equal(blur_matrix(flat, 1.5), flat)
  ramp <- matrix(0:79, 8, 10, byrow = TRUE)
  # linear structure is kept away from the edges
  expect_equal(blur_matrix(ramp, 1)[4:5, 4:7], ramp[4:5, 4:7])
  spike <- matrix(0, 21, 21)
  spike[11, 11] <- 100
  b <- blur_matrix(spike, 2)
  expect_equal(sum(b), 100)
  expect_lt(b[11, 11], 100)
  expect_equal(b[11, 9], b[9, 11])
  expect_identical(blur_matrix(spike, 0), spike)
})

test_that("blurred regions are filtered with a margin around them", {
  m <- tidymontage(local_montage_images(), x = condition, channel = "C1") |>
    add_crop(width = 4, height = 3.2, center = c(2, 2), units = "px", center_units = "px")
  p <- montage_layout_space(m, call = NULL)$panels
  # a spike just outside the crop (x 0-3, y 0-3; 0-based pixel 5, 2)
  spike <- matrix(0, 8, 10)
  spike[3, 6] <- 100
  expect_equal(sum(panel_pixels(spike, p, 1)), 0)
  b <- blurred_panel_pixels(spike, p, 1, 1)
  expect_equal(dim(b), dim(panel_pixels(spike, p, 1)))
  expect_gt(b[2, 4], 0)
  expect_equal(b, blur_matrix(spike, 1)[1:3, 1:4])
})

test_that("only the chosen views and channels are blurred", {
  node <- list(pixel_size = 0.1)
  blur <- list(sigma = 0.1, units = "um", view = "zoom", channel = NULL)
  expect_equal(blur_sigma_px(blur, "zoom", "C1", "C1", node, NULL), 1)
  expect_equal(blur_sigma_px(blur, "crop", "C1", "C1", node, NULL), 0)
  blur$channel <- "C2"
  expect_equal(blur_sigma_px(blur, "zoom", "C1", "C1", node, NULL), 0)
  # in a merge, the chosen member is blurred
  expect_equal(blur_sigma_px(blur, "zoom", "merge", "C2", node, NULL), 1)
  blur$channel <- "merge"
  expect_equal(blur_sigma_px(blur, "zoom", "merge", "C1", node, NULL), 1)
  blur$units <- "px"
  blur$sigma <- 2
  expect_equal(blur_sigma_px(blur, "zoom", "merge", "C1", list(pixel_size = NA), NULL), 2)
  blur$units <- "um"
  expect_error(blur_sigma_px(blur, "zoom", "merge", "C1", list(pixel_size = NA), NULL), "no known pixel size")
})

test_that("a blurred montage changes only the chosen panels", {
  base <- tidymontage(local_montage_images(), x = c(condition, view), channel = "C1") |>
    adjust_exposure(min = 0, max = "p100") |>
    add_zoom(width = 0.5, height = 0.4, center = c(0.25, 0.25))
  plain <- montage_build(base, call = NULL)
  blurred <- montage_build(add_blur(base, sigma = 0.1, view = "zoom"), call = NULL)
  zoom <- plain$panels$view == "zoom"
  expect_identical(blurred$rasters[!zoom], plain$rasters[!zoom])
  expect_false(identical(blurred$rasters[zoom], plain$rasters[zoom]))
  # display ranges come from the raw images
  expect_equal(blurred$panels$display_max, plain$panels$display_max)
})

test_that("add_blur() replaces, validates and prints", {
  m <- tidymontage(local_montage_images(), x = condition) |> add_zoom(width = 0.3)
  twice <- add_blur(add_blur(m, sigma = 1, units = "px"), sigma = 0.05, view = zoom)
  expect_equal(montage_spec(twice)$blur$sigma, 0.05)
  expect_equal(montage_spec(twice)$blur$view, "zoom")
  expect_equal(format(twice$steps[[3]]), 'add_blur(sigma = 0.05, view = "zoom")')
  expect_equal(
    format(add_blur(m, sigma = 2, units = "px", channel = c("C1", "C2"))$steps[[2]]),
    'add_blur(sigma = 2, units = "px", channel = c("C1", "C2"))'
  )
  expect_error(add_blur(m, sigma = -1), "0 or more")
  expect_error(montage_build(add_blur(m, sigma = 1, view = "inset"), call = NULL), "unknown view")
  expect_error(montage_build(add_blur(m, sigma = 1, channel = "GFP"), call = NULL), "unknown channel")
})
