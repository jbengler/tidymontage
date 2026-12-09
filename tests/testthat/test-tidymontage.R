test_that("tidymontage() starts a montage without steps", {
  m <- tidymontage(montage_data(example_images()))
  expect_s3_class(m, "tidymontage")
  expect_true(is_tidymontage(m))
  expect_named(m, c("images", "data", "setup", "steps"))
  expect_s3_class(m$images, "tbl_df")
  expect_equal(m$steps, list())
})

test_that("montage_data() accepts plain data frames", {
  m <- tidymontage(montage_data(as.data.frame(example_images())))
  expect_s3_class(m$images, "tbl_df")
})

test_that("montage_data() validates its inputs", {
  expect_snapshot(error = TRUE, {
    montage_data("not a data frame")
    montage_data(example_images()[, "filepath"])
    montage_data(transform(example_images(), img = 1:4))
    montage_data(dplyr::mutate(example_images(), filepath = 1:4))
    montage_data(dplyr::mutate(example_images(), view = "a"))
  })
})

test_that("tidymontage() needs montage data", {
  expect_snapshot(error = TRUE, {
    tidymontage(example_images())
    tidymontage("not data")
    tidymontage(tidymontage(montage_data(example_images())))
  })
})

test_that("is_tidymontage() is FALSE for other objects", {
  expect_false(is_tidymontage(example_images()))
  expect_false(is_tidymontage(montage_data(example_images())))
  expect_false(is_tidymontage(NULL))
})
