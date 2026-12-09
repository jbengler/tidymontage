# local_montage_images(): two files of 10 x 8 px, 0.1 um pixels.

gadget_data <- function(env = parent.frame()) montage_data(local_montage_images(env))

# a crop of 6 x 6 px and a zoom of 2 x 2 px, drawn at the image centres
two_regions <- function(files) {
  regions <- gadget_add_region(list(), files, "crop", 5, 4, 6.4, 6.4)
  gadget_add_region(regions, files, "zoom", 5, 4, 2, 2)
}

test_that("drawn regions get their size, a name, and a place on every image", {
  files <- data_files(local_montage_images())
  regions <- two_regions(files)
  expect_equal(vapply(regions, `[[`, "", "type"), c("crop", "zoom"))
  crop <- regions[[1]]
  expect_equal(c(crop$width, crop$height, crop$units), c("0.6", "0.6", "um"))
  expect_equal(crop$at$x, c(5, 5))
  expect_equal(crop$at$angle, c(0, 0))
  z <- regions[[2]]
  expect_true(all(is.na(z$at$angle)))
  # one crop only; zooms get their own names, and come first-drawn first
  expect_identical(gadget_add_region(regions, files, "crop", 3, 3, 2, 2), regions)
  regions <- gadget_add_region(regions, files, "zoom", 6, 3, 2, 4)
  expect_equal(regions[[3]]$name, "zoom 2")
  expect_equal(c(regions[[3]]$width, regions[[3]]$height), c(0.2, 0.4))
  # pixels for images without a pixel size
  fake <- data_files(example_images())
  expect_equal(gadget_add_region(list(), fake, "crop", 5, 5, 4, 4)[[1]]$units, "px")
})

test_that("a drawn zoom keeps its offset in the crop on the other images", {
  files <- data_files(local_montage_images())
  regions <- gadget_add_region(list(), files, "crop", 5, 4, 6, 6)
  # the crop elsewhere, and turned by 90 degrees, on ko.tif
  regions <- gadget_move(regions, files, "ko.tif", "crop", 4, 4, angle = 90)
  regions <- gadget_add_region(regions, files, "zoom", 6, 4, 2, 2)
  expect_equal(regions[[2]]$at$x, c(6, 4))
  expect_equal(regions[[2]]$at$y, c(4, 3))
  # without a crop: the same relative position
  regions <- gadget_add_region(list(), files, "zoom", 2, 6, 2, 2)
  expect_equal(regions[[1]]$at$x, c(2, 2))
})

test_that("moves are rounded and kept on the image; zooms that follow keep no angle", {
  files <- data_files(local_montage_images())
  regions <- two_regions(files)
  r <- gadget_move(regions, files, "ko.tif", "crop", 3.4, 20, angle = 190.04)
  expect_equal(r[[1]]$at$x, c(5, 3))
  expect_equal(r[[1]]$at$y, c(4, 8))
  expect_equal(r[[1]]$at$angle, c(0, -170))
  r <- gadget_move(r, files, "ko.tif", "zoom", 4, 4, angle = 30)
  expect_true(all(is.na(r[[2]]$at$angle)))
  expect_identical(gadget_move(r, files, "ko.tif", "nope", 1, 1), r)
})

test_that("resizing on the master gives whole pixels or um with one decimal", {
  files <- data_files(local_montage_images())
  regions <- two_regions(files)
  r <- gadget_resize(regions, files, "crop", 5.04, 3.96)
  expect_equal(c(r[[1]]$width, r[[1]]$height), c(0.5, 0.4))
  # at least two pixels; other regions and positions untouched
  r <- gadget_resize(r, files, "zoom", 0.3, 1)
  expect_equal(c(r[[2]]$width, r[[2]]$height), c(0.2, 0.2))
  expect_identical(r[[1]]$at, regions[[1]]$at)
  regions[[1]]$units <- "px"
  expect_equal(gadget_resize(regions, files, "crop", 5.6, 3.2)[[1]]$width, 6)
  expect_identical(gadget_resize(regions, files, "nope", 5, 5), regions)
})

test_that("problems and the overlay show regions beyond the image or the crop", {
  files <- data_files(local_montage_images())
  regions <- two_regions(files)
  expect_equal(nrow(gadget_problems(regions, files)), 0)
  # the zoom beyond the crop on ko.tif
  bad <- gadget_move(regions, files, "ko.tif", "zoom", 9, 4)
  p <- gadget_problems(bad, files)
  expect_equal(p$file, "ko.tif")
  expect_equal(p$problem, "reaches beyond the crop")
  # the crop turned beyond the image: only the crop is the problem
  bad <- gadget_move(regions, files, "ctrl.tif", "crop", 5, 4, angle = 45)
  p <- gadget_problems(bad, files)
  expect_equal(p$name, "crop")
  expect_equal(p$problem, "reaches beyond the image")

  ov <- gadget_overlay(files, bad, list(), "ctrl.tif", sel = "crop")
  expect_equal(c(ov$w, ov$h), c(10, 8))
  expect_true(ov$master)
  expect_false(gadget_overlay(files, bad, list(), "ko.tif")$master)
  expect_true(ov$regions[[1]]$bad)
  expect_true(ov$regions[[1]]$sel)
  expect_equal(ov$regions[[1]]$w, 6)
  expect_equal(ov$regions[[1]]$size, "0.6 \u00d7 0.6 \u00b5m")
  # a zoom that rotates with the crop is drawn at the crop's angle, without handle
  expect_equal(ov$regions[[2]]$angle, 45)
  expect_false(ov$regions[[2]]$turn)
})

test_that("the gadget server draws, moves, edits and deletes regions", {
  skip_if_not_installed("shiny")
  d <- gadget_data()
  shiny::testServer(gadget_server(d, "cells"), {
    session$setInputs(file = "ctrl.tif", tool = "crop")
    session$setInputs(draw_end = list(type = "crop", x = 5, y = 4, w = 6, h = 6))
    expect_equal(state$sel, "crop")
    # one crop only
    session$setInputs(draw_end = list(type = "crop", x = 3, y = 3, w = 2, h = 2))
    expect_equal(length(state$regions), 1)
    session$setInputs(tool = "zoom")
    # no zoom yet: nothing selected
    expect_null(state$sel)
    session$setInputs(draw_end = list(type = "zoom", x = 5, y = 4, w = 2, h = 2))
    session$setInputs(draw_end = list(type = "zoom", x = 6, y = 3, w = 2, h = 2))
    expect_equal(vapply(state$regions, `[[`, "", "name"), c("crop", "zoom", "zoom 2"))
    expect_equal(state$sel, "zoom 2")
    # each tool selects a region of its own kind, the last
    session$setInputs(tool = "crop")
    expect_equal(state$sel, "crop")
    session$setInputs(tool = "zoom")
    expect_equal(state$sel, "zoom 2")
    # a click selects, a click on nothing lets go
    session$setInputs(click = list(x = 5, y = 4, region = "zoom"))
    expect_equal(state$sel, "zoom")
    session$setInputs(click = list(x = 1, y = 1))
    expect_null(state$sel)
    # move and rotate the crop
    session$setInputs(tool = "crop")
    session$setInputs(drag_end = list(name = "crop", x = 4.6, y = 4, angle = 10, turn = TRUE))
    expect_equal(state$regions[[1]]$at$x, c(5, 5))
    expect_equal(state$regions[[1]]$at$angle, c(10, 0))
    # arrow keys nudge the selected region (Shift: 10 px, kept on the image)
    session$setInputs(key = list(key = "ArrowRight"))
    expect_equal(state$regions[[1]]$at$x, c(6, 5))
    session$setInputs(key = list(key = "ArrowUp", shift = TRUE))
    expect_equal(state$regions[[1]]$at$y, c(0, 4))
    session$setInputs(drag_end = list(name = "crop", x = 5, y = 4, angle = 10, turn = TRUE))
    # nothing selected: left and right go from image to image
    session$setInputs(key = list(key = "Escape"))
    expect_null(state$sel)
    session$setInputs(key = list(key = "ArrowRight"))
    expect_equal(state$regions[[1]]$at$x, c(5, 5))
    # the zoom gets an angle of its own on this image, starting from the crop's
    session$setInputs(tool = "zoom", file = "ctrl.tif")
    session$setInputs(click = list(x = 5, y = 4, region = "zoom"))
    session$setInputs(follow_crop = FALSE)
    expect_equal(state$regions[[2]]$at$angle, c(10, NA))
    session$setInputs(follow_crop = TRUE)
    expect_equal(state$regions[[2]]$at$angle, c(NA_real_, NA_real_))
    session$setInputs(follow_crop = FALSE)
    # on other images, regions can't be drawn, scaled, renamed or deleted
    session$setInputs(file = "ko.tif")
    expect_equal(state$visited, c("ctrl.tif", "ko.tif"))
    session$setInputs(draw_end = list(type = "zoom", x = 5, y = 4, w = 2, h = 2))
    session$setInputs(resize_end = list(name = "zoom", w = 4, h = 4), name = "spine")
    session$setInputs(key = list(key = "Backspace"))
    expect_equal(length(state$regions), 3)
    expect_equal(state$regions[[2]]$width, 0.2)
    expect_equal(state$regions[[2]]$name, "zoom")
    # but positions, angles and rotating with the crop are per image
    session$setInputs(drag_end = list(name = "zoom", x = 6, y = 5, angle = -5, turn = TRUE))
    expect_equal(state$regions[[2]]$at$x, c(5, 6))
    expect_equal(state$regions[[2]]$at$angle, c(10, NA))
    session$setInputs(follow_crop = TRUE)
    session$setInputs(follow_crop = FALSE)
    session$setInputs(drag_end = list(name = "zoom", x = 6, y = 5, angle = -5, turn = TRUE))
    expect_equal(state$regions[[2]]$at$angle, c(10, -5))
    # scale, rename and delete on the master
    session$setInputs(file = "ctrl.tif", resize_end = list(name = "zoom", w = 4.2, h = 2))
    expect_equal(c(state$regions[[2]]$width, state$regions[[2]]$height), c(0.4, 0.2))
    session$setInputs(name = "spine")
    expect_equal(state$regions[[2]]$name, "spine")
    expect_equal(state$sel, "spine")
    session$setInputs(name = "crop")
    expect_equal(state$regions[[2]]$name, "spine")
    session$setInputs(key = list(key = "Backspace"))
    expect_equal(vapply(state$regions, `[[`, "", "name"), c("crop", "zoom 2"))
    expect_null(state$sel)
    # the zoom tool doesn't delete the crop
    session$setInputs(click = list(x = 5, y = 4, region = "crop"))
    session$setInputs(key = list(key = "Delete"))
    expect_equal(length(state$regions), 2)
  })
})

test_that("arrowheads are added, selected, moved and deleted like band labels", {
  skip_if_not_installed("shiny")
  d <- gadget_data()
  shiny::testServer(gadget_server(d, "cells"), {
    session$setInputs(file = "ctrl.tif", tool = "arrows")
    session$setInputs(click = list(x = 2.2, y = 3.7))
    session$setInputs(click = list(x = 6, y = 6))
    expect_equal(state$arrows[[1]]$name, "arrows")
    expect_equal(state$arrows[[1]]$at$x, c(2, 6))
    # the new one is selected; outside the image: nothing
    expect_equal(state$asel, 2)
    session$setInputs(click = list(x = 20, y = 3))
    expect_equal(nrow(state$arrows[[1]]$at), 2)
    # select by clicking, move with the keys or by dragging
    session$setInputs(click = list(x = 2, y = 4, row = 1))
    expect_equal(state$asel, 1)
    session$setInputs(key = list(key = "ArrowDown"))
    expect_equal(state$arrows[[1]]$at$y, c(5, 6))
    session$setInputs(arrow_end = list(row = 2, x = 7.4, y = 1))
    expect_equal(state$asel, 2)
    expect_equal(state$arrows[[1]]$at$x, c(2, 7))
    # Backspace deletes the selected one
    session$setInputs(key = list(key = "Backspace"))
    expect_equal(state$arrows[[1]]$at$x, 2)
    expect_null(state$asel)
    # per image
    session$setInputs(file = "ko.tif", click = list(x = 3, y = 3))
    expect_equal(state$arrows[[1]]$at$file, c("ctrl.tif", "ko.tif"))
  })
})

test_that("the gadget edits the data's first arrow set and keeps the others", {
  skip_if_not_installed("shiny")
  d <- gadget_data() |>
    mark_arrows("vesicles", at = tibble::tibble(file = "ctrl.tif", x = 1, y = 1)) |>
    mark_arrows("nuclei", at = tibble::tibble(file = "ko.tif", x = 2, y = 2))
  shiny::testServer(gadget_server(d, "cells"), {
    session$setInputs(file = "ctrl.tif", tool = "arrows", click = list(x = 5, y = 5))
    expect_equal(vapply(state$arrows, `[[`, "", "name"), c("vesicles", "nuclei"))
    expect_equal(state$arrows[[1]]$at$x, c(1, 5))
    expect_equal(state$arrows[[2]]$at$x, 2)
  })
})

test_that("the gadget opens with the data's marks and prints code that rebuilds them", {
  skip_if_not_installed("shiny")
  d <- test_data(crop = 0.6, zooms = 0.2, arrows = tibble::tibble(file = "ko.tif", x = 3, y = 3))
  shiny::testServer(gadget_server(d, "cells"), {
    expect_equal(state$visited, c("ctrl.tif", "ko.tif"))
    expect_equal(state$sel, "crop")
    expect_equal(length(state$arrows), 1)
  })
  images <- d$images
  d$inputs <- list(images = quote(images))
  out <- utils::capture.output(code <- gadget_done(d, unname(d$regions), unname(d$arrows), "cells", "ko.tif"))
  expect_match(out[length(out)], "Not opened in the gadget", fixed = TRUE)
  cells <- NULL
  eval(parse(text = code))
  expect_identical(unname(cells$regions), unname(d$regions))
  expect_identical(cells$arrows, d$arrows)
})

test_that("montage_gadget() needs data and an interactive session", {
  d <- montage_data(example_images())
  expect_error(montage_gadget(tidymontage(d)), "opens the data, not a figure")
  expect_error(montage_gadget(d$images), "needs data from")
  expect_error(montage_gadget(d), "interactive session")
})
