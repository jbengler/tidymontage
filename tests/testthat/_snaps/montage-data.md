# montage_data() holds images and marks, and prints them

    Code
      print(d)
    Output
      <montage_data> 4 images from 2 files, 2 channels
    Message
      i Nothing marked yet: mark positions with `montage_gadget()`.

---

    Code
      print(d)
    Output
      <montage_data> 4 images from 2 files, 2 channels
        crop "cell": 0.6 x 0.5 um
        zoom "spine": 0.2 x 0.2 um, rotates with the crop
        zoom "own": 2 x 2 px
        zoom "mixed": 0.2 x 0.2 um, rotates with the crop on 1 of 2 images
        arrows "vesicles": 2 arrowheads

# the data's code rebuilds the data

    Code
      print(code)
    Output
      # Data from montage_gadget(cells)
      cells <-
        montage_data(images) |>
        mark_crop("cell", width = 0.6, height = 0.5, at = tibble::tribble(
          ~file,       ~x, ~y, ~angle,
          "ctrl.tif",   5,  4,      0,
          "ko.tif",   4.5,  4,     10
        )) |>
        mark_zoom("spine", width = 0.2, at = tibble::tribble(
          ~file,      ~x, ~y,
          "ctrl.tif",  5,  4,
          "ko.tif",    5,  4
        )) |>
        mark_zoom("own", width = 2, units = "px", at = tibble::tribble(
          ~file,      ~x, ~y, ~angle,
          "ctrl.tif",  4,  4,      5,
          "ko.tif",    4,  4,      5
        )) |>
        mark_zoom("mixed", width = 0.2, at = tibble::tribble(
          ~file,      ~x, ~y, ~angle,
          "ctrl.tif",  5,  5,     NA,
          "ko.tif",    5,  5,     20
        )) |>
        mark_arrows("vesicles", at = tibble::tribble(
          ~file,      ~x, ~y,
          "ctrl.tif",  3,  2,
          "ctrl.tif",  4,  2
        ))

# marks are validated

    Code
      mark_crop(d, "crop", width = 0.4)
    Condition
      Error in `mark_crop()`:
      ! `at` is missing: where is the crop on each image?
    Code
      mark_crop(d, "crop", width = 0.4, at = c(5, 4))
    Condition
      Error in `mark_crop()`:
      ! `at` must be a data frame with columns file, x and y, not a double vector.
      i Positions are given per image, in pixels.
    Code
      mark_crop(d, "crop", width = 0.4, at = at(5, 4)[1, ])
    Condition
      Error in `mark_crop()`:
      ! `at` needs a position for every image.
      x Missing: 'ko.tif'.
    Code
      mark_crop(d, "crop", width = 0.4, at = rbind(at(5, 4), at(5, 4)))
    Condition
      Error in `mark_crop()`:
      ! `at` has more than one position for 'ctrl.tif' and 'ko.tif'.
    Code
      mark_crop(d, "crop", width = 0.4, at = at(5, 4, z = 1))
    Condition
      Error in `mark_crop()`:
      ! `at` can't have the column z.
    Code
      mark_crop(d, "crop", width = 0.4, at = at(c(5, 50), 4))
    Condition
      Error in `mark_crop()`:
      ! Positions must lie within the image, in pixels from 0 to its width or height.
      x Outside: 'ko.tif'.
    Code
      mark_crop(d, "crop", width = 0.4, at = at(5, NA_real_))
    Condition
      Error in `mark_crop()`:
      ! `at` can't have missing files or positions.
    Code
      mark_crop(d, "full", width = 0.4, at = at(5, 4))
    Condition
      Error in `mark_crop()`:
      ! "full" is reserved for the view of the full image; choose another name.
    Code
      mark_crop(d, c("a", "b"), width = 0.4, at = at(5, 4))
    Condition
      Error in `mark_crop()`:
      ! `name` must be a single non-empty string.
    Code
      mark_crop(d, "crop", width = 0, at = at(5, 4))
    Condition
      Error in `mark_crop()`:
      ! `width` must be a single positive number.
    Code
      mark_crop(mark_crop(d, "a", width = 0.4, at = at(5, 4)), "b", width = 0.4, at = at(
        5, 4))
    Condition
      Error in `mark_crop()`:
      ! The data has a crop already: "a".
      i A montage has one crop; mark further regions with `mark_zoom()`.
    Code
      mark_zoom(mark_crop(d, "a", width = 0.4, at = at(5, 4)), "a", width = 0.2, at = at(
        5, 4))
    Condition
      Error in `mark_zoom()`:
      ! The name "a" is already used by the crop.

