at <- function(x, y, ...) tibble::tibble(file = c("ctrl.tif", "ko.tif"), x = x, y = y, ...)

test_that("montage_data() holds images and marks, and prints them", {
  d <- montage_data(local_montage_images())
  expect_true(is_montage_data(d))
  expect_false(is_montage_data(d$images))
  expect_snapshot(print(d))

  d <- d |>
    mark_crop("cell", width = 0.6, height = 0.5, at = at(5, 4, angle = c(0, 10))) |>
    mark_zoom("spine", width = 0.2, at = at(5, 4)) |>
    mark_zoom("own", width = 2, units = "px", at = at(4, 4, angle = 5)) |>
    mark_zoom("mixed", width = 0.2, at = at(5, 5, angle = c(NA, 20))) |>
    mark_arrows("vesicles", at = tibble::tibble(file = "ctrl.tif", x = c(3, 4), y = 2))
  expect_snapshot(print(d))
  # the crop comes first, then the zooms in the order they were marked
  expect_equal(names(d$regions), c("cell", "spine", "own", "mixed"))
  expect_equal(d$regions$spine$at$angle, c(NA_real_, NA_real_))
  expect_equal(d$regions$own$at$angle, c(5, 5))
})

test_that("the data's code rebuilds the data", {
  images <- local_montage_images()
  d <- montage_data(images) |>
    mark_crop("cell", width = 0.6, height = 0.5, at = at(c(5, 4.5), 4, angle = c(0, 10))) |>
    mark_zoom("spine", width = 0.2, at = at(5, 4)) |>
    mark_zoom("own", width = 2, units = "px", at = at(4, 4, angle = 5)) |>
    mark_zoom("mixed", width = 0.2, at = at(5, 5, angle = c(NA, 20))) |>
    mark_arrows("vesicles", at = tibble::tibble(file = "ctrl.tif", x = c(3, 4), y = 2))
  code <- data_code(d, "cells")
  expect_snapshot(print(code))
  cells <- NULL
  eval(parse(text = code))
  expect_identical(cells$regions, d$regions)
  expect_identical(cells$arrows, d$arrows)

  # nothing marked
  expect_equal(unclass(data_code(montage_data(images), "cells"))[2], "cells <- montage_data(images)")
  # images given as code are written as `images`
  code <- data_code(montage_data(local_montage_images()), "my cells")
  expect_equal(unclass(code)[2], "`my cells` <- montage_data(images)")
  expect_equal(attr(code, "undefined"), "images")
})

test_that("marks are validated", {
  d <- montage_data(local_montage_images())
  expect_snapshot(error = TRUE, {
    mark_crop(d, "crop", width = 0.4)
    mark_crop(d, "crop", width = 0.4, at = c(5, 4))
    mark_crop(d, "crop", width = 0.4, at = at(5, 4)[1, ])
    mark_crop(d, "crop", width = 0.4, at = rbind(at(5, 4), at(5, 4)))
    mark_crop(d, "crop", width = 0.4, at = at(5, 4, z = 1))
    mark_crop(d, "crop", width = 0.4, at = at(c(5, 50), 4))
    mark_crop(d, "crop", width = 0.4, at = at(5, NA_real_))
    mark_crop(d, "full", width = 0.4, at = at(5, 4))
    mark_crop(d, c("a", "b"), width = 0.4, at = at(5, 4))
    mark_crop(d, "crop", width = 0, at = at(5, 4))
    mark_crop(mark_crop(d, "a", width = 0.4, at = at(5, 4)), "b", width = 0.4, at = at(5, 4))
    mark_zoom(mark_crop(d, "a", width = 0.4, at = at(5, 4)), "a", width = 0.2, at = at(5, 4))
  })
  # marking again replaces
  d2 <- mark_crop(mark_crop(d, "a", width = 0.4, at = at(5, 4)), "a", width = 0.6, at = at(5, 4))
  expect_equal(d2$regions$a$width, 0.6)
})

test_that("file names must be unique and hold one series", {
  images <- local_montage_images()
  other <- images
  other$filepath <- file.path("elsewhere", basename(other$filepath))
  expect_error(montage_data(rbind(images, other)), "more than one folder")
  images$series <- c(1, 2, 1, 1)
  expect_error(montage_data(images), "several image series")
})

test_that("dplyr verbs work on the images and keep the marks", {
  skip_if_not_installed("dplyr")
  d <- test_data(crop = 0.4)
  ko <- dplyr::filter(d, condition == "ko")
  expect_true(is_montage_data(ko))
  expect_equal(unique(ko$images$condition), "ko")
  expect_identical(ko$regions, d$regions)
  expect_equal(nrow(get_panels(add_crop(tidymontage(ko, x = channel)))), 2)

  m <- dplyr::mutate(d, genotype = toupper(condition))
  expect_true("genotype" %in% names(m$images))
  expect_equal(dplyr::arrange(d, dplyr::desc(condition))$images$condition[1], "ko")
  s <- dplyr::summarise(d, img = max(img), .by = c(filepath, channel, condition))
  expect_equal(nrow(s$images), 4)
  expect_error(dplyr::summarise(d, n = dplyr::n()), "must contain")
})
