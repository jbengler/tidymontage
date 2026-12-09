# local_montage_images(): two conditions x two channels, 10 x 8 pixels.

arrow_space <- function(m) montage_layout_space(m, call = NULL)

# arrows on both images, at relative positions
both <- function(x, y) tibble::tibble(file = c("ctrl.tif", "ko.tif"), x = x * 10, y = y * 8)

test_that("arrowheads are drawn on every panel of an image, at the same place", {
  at <- tibble::tibble(file = c("ctrl.tif", "ctrl.tif", "ko.tif"), x = c(5, 2, 8), y = c(4, 2, 6))
  m <- tidymontage(test_data(arrows = at), x = condition) |>
    add_merge(C1, C2) |>
    add_arrows()
  s <- arrow_space(m)
  p <- s$panels
  ar <- s$arrows
  # ctrl: two arrows on C1, C2 and the merge; ko: one on each
  expect_equal(as.vector(table(p$condition[ar$panel])), c(6, 3))
  # same relative place in each panel
  rel_x <- (ar$x - p$xmin[ar$panel]) / (p$xmax[ar$panel] - p$xmin[ar$panel])
  rel_y <- (ar$y - p$ymin[ar$panel]) / (p$ymax[ar$panel] - p$ymin[ar$panel])
  ctrl <- p$condition[ar$panel] == "ctrl"
  expect_equal(sort(unique(round(rel_x[ctrl], 6))), c(0.2, 0.5))
  expect_equal(unique(round(rel_x[!ctrl], 6)), 0.8)
  expect_equal(unique(round(rel_y[!ctrl], 6)), 0.75)
  expect_equal(unique(ar$color), "white")
})

test_that("pixel positions, crops and zooms map to the region shown", {
  # pixel (6, 4) of the 10 x 8 image; the crop shows x 3-8, y 2-7 (1-based)
  d <- test_data(crop = list(width = 6, height = 6 * 0.8, units = "px"), arrows = both(0.6, 0.5))
  m <- tidymontage(d, x = condition, channel = "C1") |>
    add_crop() |>
    add_arrows()
  s <- arrow_space(m)
  p <- s$panels[s$arrows$panel[1], ]
  sx <- (p$xmax - p$xmin) / (p$.x1 - p$.x0 + 1)
  expect_equal(s$arrows$x[1], p$xmin + (6 - (p$.x0 - 1)) * sx)

  # tips outside a zoom are left out there
  d <- test_data(zooms = list(width = 5, height = 4, center = c(0.25, 0.25), units = "px"), arrows = both(0.9, 0.9))
  m <- tidymontage(d, x = c(condition, view), channel = "C1") |>
    add_zoom() |>
    add_arrows()
  s <- arrow_space(m)
  expect_equal(unique(s$panels$view[s$arrows$panel]), "full")
})

test_that("arrowheads contrast with the panel unless coloured", {
  d <- test_data(arrows = both(0.5, 0.5)) |> mark_arrows("more", at = both(0.3, 0.3))
  m <- tidymontage(d, x = condition) |>
    adjust_colors(C1 = "black") |>
    add_arrows("arrows")
  s <- arrow_space(m)
  expect_equal(
    s$arrows$color,
    ifelse(s$panels$channel[s$arrows$panel] == "C1", "black", "white")
  )
  s <- arrow_space(add_arrows(m, "more", color = "yellow", size = 3))
  expect_equal(sum(s$arrows$color == "yellow"), 4)
  expect_equal(unique(s$arrows$size[s$arrows$color == "yellow"]), 3)
})

test_that("arrowheads point up-left from their tip and are drawn clipped", {
  h <- arrowhead_polygon(10, 10, 2)
  expect_equal(c(h$x[1], h$y[1]), c(10, 10))
  expect_true(all(h$x[2:3] > 10 | h$y[2:3] > 10))
  expect_equal(mean(h$x[2:3]) - 10, mean(h$y[2:3]) - 10)

  m <- tidymontage(test_data(arrows = both(0.5, 0.5)), x = condition, channel = "C1") |> add_arrows()
  el <- montage_elements(m)
  expect_true(all(c("arrows-1", "arrows-2") %in% names(el)))
  expect_true(isTRUE(el[["arrows-1"]]$vp$clip))
})

test_that("mark_arrows() and add_arrows() validate and print", {
  d <- montage_data(local_montage_images())
  expect_error(mark_arrows(d, "a", c(1, 2)), "must be a data frame")
  expect_error(mark_arrows(d, "a", data.frame(file = "ctrl.tif", x = 5)), "Missing: y")
  expect_error(mark_arrows(d, "a", data.frame(file = "nope.tif", x = 5, y = 4)), "not in the data")
  expect_error(mark_arrows(d, "a", data.frame(file = "ctrl.tif", x = 50, y = 4)), "within the image")
  expect_error(mark_arrows(d, "a"), "missing")

  m <- tidymontage(test_data(arrows = both(0.5, 0.5)))
  expect_error(add_arrows(m, size = 0), "positive number")
  expect_error(add_arrows(m, color = "nope"), "valid colour")
  expect_error(add_arrows(m, "b"), "no arrowheads \"b\"")
  expect_error(add_arrows(tidymontage(d)), "no arrowheads")

  expect_equal(format(add_arrows(m)$steps[[1]]), "add_arrows(\"arrows\")")
  expect_equal(
    format(add_arrows(m, size = 3, color = "red")$steps[[1]]),
    "add_arrows(\"arrows\", size = 3, color = \"red\")"
  )
  # images without arrows are fine
  expect_silent(mark_arrows(d, "a", data.frame(file = "ctrl.tif", x = 5, y = 4)))
})
