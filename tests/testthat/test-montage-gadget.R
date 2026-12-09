# local_montage_images(): two files of 10 x 8 px, 0.1 um pixels.

gadget_data <- function(env = parent.frame()) montage_data(local_montage_images(env))

test_that("new regions get default sizes and positions on all images", {
  files <- data_files(local_montage_images())
  regions <- gadget_new_region(list(), "zoom", files)
  # without a crop: a quarter of 80 % of the shorter side (0.8 um)
  expect_equal(regions[[1]]$width, 0.16)
  regions <- gadget_new_region(regions, "crop", files)
  # the crop comes first: 80 % of the shorter side, at the image centres
  expect_equal(vapply(regions, `[[`, "", "type"), c("crop", "zoom"))
  crop <- regions[[1]]
  expect_equal(crop$width, 0.64)
  expect_equal(crop$units, "um")
  expect_equal(crop$at$x, c(5, 5))
  expect_equal(crop$at$angle, c(0, 0))
  # further zooms sit on the crop, follow it, and get their own names
  regions <- gadget_new_region(regions, "zoom", files)
  z <- regions[[3]]
  expect_equal(z$name, "zoom 2")
  expect_true(z$follow_crop)
  expect_equal(z$at$x, crop$at$x)
  expect_true(all(is.na(z$at$angle)))
  # pixels for images without a pixel size
  fake <- data_files(example_images())
  expect_equal(gadget_new_region(list(), "crop", fake)[[1]]$units, "px")
})

test_that("new zooms go to a free spot instead of on top of each other", {
  files <- data_files(local_montage_images())
  # a crop of 8 x 8 px; zooms of 2 x 2 px
  regions <- gadget_new_region(list(), "crop", files)
  regions[[1]]$width <- regions[[1]]$height <- 0.8
  for (i in 1:4) regions <- gadget_new_region(regions, "zoom", files)
  z <- Filter(function(r) r$type == "zoom", regions)
  expect_equal(z[[1]]$width, 0.2)
  xy <- t(vapply(z, function(r) c(r$at$x[1], r$at$y[1]), numeric(2)))
  # the first at the centre, the others beside it, none overlapping
  expect_equal(xy[1, ], c(5, 4))
  d <- as.matrix(stats::dist(xy, method = "maximum"))
  expect_true(all(d[upper.tri(d)] >= 2))
  # within the crop, at the same offset on both images
  expect_true(all(abs(xy[, 1] - 5) <= 3 & abs(xy[, 2] - 4) <= 3))
  expect_equal(z[[3]]$at$x[1] - 5, z[[3]]$at$x[2] - 5)
})

test_that("moves are rounded and kept on the image; zooms that follow keep no angle", {
  files <- data_files(local_montage_images())
  regions <- gadget_new_region(gadget_new_region(list(), "crop", files), "zoom", files)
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
  regions <- gadget_new_region(gadget_new_region(list(), "crop", files), "zoom", files)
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
  regions <- gadget_new_region(gadget_new_region(list(), "crop", files), "zoom", files)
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
  expect_equal(ov$regions[[1]]$w, 6.4)
  # a zoom that follows the crop is drawn at the crop's angle and can't be turned
  expect_equal(ov$regions[[2]]$angle, 45)
  expect_false(ov$regions[[2]]$turn)
})

test_that("the gadget server adds, moves, edits and deletes regions", {
  skip_if_not_installed("shiny")
  d <- gadget_data()
  files <- data_files(d$images)
  shiny::testServer(gadget_server(d, "cells"), {
    session$setInputs(file = "ctrl.tif", tool = "crop")
    session$setInputs(add_crop = 1)
    expect_equal(state$sel, "crop")
    session$setInputs(tool = "zoom")
    # no zoom yet: nothing selected
    expect_null(state$sel)
    session$setInputs(add_zoom = 1)
    expect_equal(vapply(state$regions, `[[`, "", "name"), c("crop", "zoom"))
    expect_equal(state$sel, "zoom")
    # each tool selects a region of its own kind
    session$setInputs(tool = "crop")
    expect_equal(state$sel, "crop")
    session$setInputs(tool = "zoom")
    expect_equal(state$sel, "zoom")
    # size on the master
    session$setInputs(width = 0.3)
    expect_equal(state$regions[[2]]$width, 0.3)
    # move and turn the crop
    session$setInputs(drag_end = list(name = "crop", x = 4.6, y = 4, angle = 10, turn = TRUE))
    expect_equal(state$regions[[1]]$at$x, c(5, 5))
    expect_equal(state$regions[[1]]$at$angle, c(10, 0))
    # the zoom gets an angle of its own, starting from the crop's
    session$setInputs(region = "zoom")
    session$setInputs(follow_crop = FALSE)
    expect_equal(state$regions[[2]]$at$angle, c(10, 0))
    # on other images, sizes and the region list are locked
    session$setInputs(file = "ko.tif")
    expect_equal(state$visited, c("ctrl.tif", "ko.tif"))
    session$setInputs(width = 0.5, add_zoom = 2, delete_zoom = 1)
    expect_equal(length(state$regions), 2)
    expect_equal(state$regions[[2]]$width, 0.3)
    # but positions and angles are per image
    session$setInputs(drag_end = list(name = "zoom", x = 6, y = 5, angle = 0, turn = FALSE))
    expect_equal(state$regions[[2]]$at$x, c(5, 6))
    session$setInputs(angle = -5)
    expect_equal(state$regions[[2]]$at$angle, c(10, -5))
    # corners scale only on the master
    session$setInputs(resize_end = list(name = "zoom", w = 6, h = 6))
    expect_equal(state$regions[[2]]$width, 0.3)
    session$setInputs(file = "ctrl.tif", resize_end = list(name = "zoom", w = 4.2, h = 2))
    expect_equal(c(state$regions[[2]]$width, state$regions[[2]]$height), c(0.4, 0.2))
    # rename and delete on the master
    session$setInputs(file = "ctrl.tif", name = "spine")
    expect_equal(state$regions[[2]]$name, "spine")
    expect_equal(state$sel, "spine")
    session$setInputs(name = "crop")
    expect_equal(state$regions[[2]]$name, "spine")
    session$setInputs(key = list(key = "Delete"))
    expect_equal(vapply(state$regions, `[[`, "", "name"), "crop")
    expect_null(state$sel)
    # the zoom tool doesn't delete the crop
    session$setInputs(key = list(key = "Delete"), delete_zoom = 2)
    expect_equal(length(state$regions), 1)
  })
})

test_that("the gadget server places and removes arrowheads", {
  skip_if_not_installed("shiny")
  d <- gadget_data()
  shiny::testServer(gadget_server(d, "cells"), {
    session$setInputs(file = "ctrl.tif", tool = "arrows")
    session$setInputs(click = list(x = 2.2, y = 3.7))
    session$setInputs(click = list(x = 6, y = 6))
    expect_equal(state$arrows[[1]]$name, "arrows")
    expect_equal(state$arrows[[1]]$at$x, c(2, 6))
    # outside the image: nothing
    session$setInputs(click = list(x = 20, y = 3))
    expect_equal(nrow(state$arrows[[1]]$at), 2)
    # a click on an arrowhead removes it
    session$setInputs(click = list(x = 2, y = 4, set = "arrows", j = 1))
    expect_equal(state$arrows[[1]]$at$x, 6)
    # a new set becomes the current one
    session$setInputs(new_set = "vesicles", add_set = 1)
    expect_equal(state$set, "vesicles")
    session$setInputs(file = "ko.tif", click = list(x = 3, y = 3))
    expect_equal(state$arrows[[2]]$at$file, "ko.tif")
    session$setInputs(clear_arrows = 1)
    expect_equal(nrow(state$arrows[[2]]$at), 0)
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
