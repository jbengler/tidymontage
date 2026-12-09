# montage_data() validates its inputs

    Code
      montage_data("not a data frame")
    Condition
      Error in `montage_data()`:
      ! `images` must be a data frame, not a string.
    Code
      montage_data(example_images()[, "filepath"])
    Condition
      Error in `montage_data()`:
      ! `images` must contain the columns filepath, channel, and img.
      x Missing: channel and img.
    Code
      montage_data(transform(example_images(), img = 1:4))
    Condition
      Error in `montage_data()`:
      ! Column img must be an image vector, not an integer vector.
      i Create images with `read_images()`.
    Code
      montage_data(dplyr::mutate(example_images(), filepath = 1:4))
    Condition
      Error in `montage_data()`:
      ! Column filepath must be a character vector, not an integer vector.
    Code
      montage_data(dplyr::mutate(example_images(), view = "a"))
    Condition
      Error in `montage_data()`:
      ! `images` can't have a column named view: it is reserved for the montage views.

# tidymontage() needs montage data

    Code
      tidymontage(example_images())
    Condition
      Error in `tidymontage()`:
      ! `data` must be data from `montage_data()`, not a data frame.
      i Wrap the images first: `tidymontage(montage_data(images))`.
    Code
      tidymontage("not data")
    Condition
      Error in `tidymontage()`:
      ! `data` must be data from `montage_data()`, not a string.
    Code
      tidymontage(tidymontage(montage_data(example_images())))
    Condition
      Error in `tidymontage()`:
      ! `data` must be data from `montage_data()`, not a figure from `tidymontage()`.
      i Marks belong to the data: mark it there, then make the figure again with `tidymontage()`.

