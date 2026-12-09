# local_montage_images(): two conditions x two channels (C1, C2).

rn_space <- function(m) montage_layout_space(m, call = NULL)

test_that("renamed channels and views show in headers, keys stay", {
  m <- tidymontage(test_data(zooms = 0.2), x = c(condition, view), y = channel) |>
    rename_channels(C1 = "Tom20", merge = "Merge") |>
    add_merge(C1, C2) |>
    add_zoom() |>
    rename_views(full = "Overview", zoom = "Inset")
  s <- rn_space(m)
  labels <- s$labels$label
  expect_true(all(c("Tom20", "C2", "Merge", "Overview", "Inset") %in% labels))
  expect_false(any(c("C1", "merge", "full", "zoom") %in% labels))
  # panels keep the original names
  expect_setequal(unique(s$panels$channel), c("C1", "C2", "merge"))
  expect_setequal(unique(s$panels$view), c("full", "zoom"))
  # later renames win
  s <- rn_space(rename_channels(m, C1 = "TOM20"))
  expect_true("TOM20" %in% s$labels$label)
})

test_that("renames reach hero labels, the legend and previews", {
  images <- local_montage_images()
  m <- tidymontage(test_data(crop = 0.6, zooms = 0.3, images = images), x = condition, layout = layout_hero()) |>
    add_merge(C1, C2) |>
    add_crop() |>
    add_zoom() |>
    rename_channels(C1 = "Tom20", C2 = "HA")
  expect_equal(unique(rn_space(m)$side_labels$label), c("Tom20", "HA"))

  legend <- rn_space(add_color_legend(m))$legend
  expect_true(all(c("Tom20", "HA") %in% legend$label))

  pv <- rn_space(preview_positions(rename_views(m, crop = "Overview")))
  expect_true("Overview" %in% pv$preview$rects$label)
})

test_that("renames are checked and print as calls", {
  m <- tidymontage(montage_data(local_montage_images()), x = condition) |> add_merge(C1, C2)
  expect_error(rename_channels(m), "must be named")
  expect_error(rename_channels(m, C1 = 1), "single non-empty strings")
  expect_error(get_panels(rename_channels(m, GFP = "x")), "unknown channel")
  expect_error(get_panels(rename_channels(m, C1 = "C2")), "would be shown as")
  expect_error(get_panels(rename_views(m, zoom = "Inset")), "unknown view")
  expect_equal(
    format(rename_channels(m, C1 = "Tom20", "Alexa Fluor 488" = "HA")$steps[[2]]),
    'rename_channels(C1 = "Tom20", `Alexa Fluor 488` = "HA")'
  )
})

test_that("channels can be given as strings or names everywhere", {
  images <- local_montage_images()
  images$channel[images$channel == "C2"] <- "Alexa Fluor 488"
  base <- tidymontage(montage_data(images), x = condition)
  spec <- function(m) montage_spec(m)
  expect_equal(spec(add_merge(base, C1, `Alexa Fluor 488`)), spec(add_merge(base, "C1", "Alexa Fluor 488")))
  expect_equal(spec(adjust_colors(base, `Alexa Fluor 488` = "red")), spec(adjust_colors(base, "Alexa Fluor 488" = "red")))
  expect_equal(
    get_panels(adjust_layout(base, channel = c(C1, `Alexa Fluor 488`))),
    get_panels(adjust_layout(base, channel = c("C1", "Alexa Fluor 488")))
  )
  expect_equal(
    get_panels(tidymontage(montage_data(images), x = condition, channel = `Alexa Fluor 488`)),
    get_panels(tidymontage(montage_data(images), x = condition, channel = "Alexa Fluor 488"))
  )
  expect_equal(unclass(panel(channel = merge)), list(channel = "merge"))
  # a variable holding levels is used for its value
  chosen <- c("C1")
  expect_equal(unique(get_panels(adjust_layout(base, channel = chosen))$channel), "C1")
})
