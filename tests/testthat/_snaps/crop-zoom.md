# add_crop() and add_zoom() find their regions in the data

    Code
      add_crop(tidymontage(montage_data(local_montage_images())))
    Condition
      Error in `add_crop()`:
      ! The data has no crop.
      i Mark it with `montage_gadget()` or `mark_crop()`.
    Code
      add_crop(m, "cell")
    Condition
      Error in `add_crop()`:
      ! The data has no crop "cell".
      i Marked: "crop".
    Code
      add_zoom(m)
    Condition
      Error in `add_zoom()`:
      ! The data has several zooms; which one?
      i Give its name: "a" and "b".
    Code
      add_zoom(m, "c")
    Condition
      Error in `add_zoom()`:
      ! The data has no zoom "c".
      i Marked: "a" and "b".
    Code
      add_zoom(add_zoom(m, "a"), "a")
    Condition
      Error in `add_zoom()`:
      ! The zoom "a" is added already.
    Code
      add_crop(m, width = -1)
    Condition
      Error in `add_crop()`:
      ! `width` must be a single positive number.
    Code
      add_crop(m, units = "mm")
    Condition
      Error in `add_crop()`:
      ! `units` must be one of "um" or "px", not "mm".
      i Did you mean "um"?
    Code
      add_crop(m, angle = "a")
    Condition
      Error in `add_crop()`:
      ! `angle` must be a single number (degrees).
    Code
      add_zoom(m, "a", box = "some")
    Condition
      Error in `add_zoom()`:
      ! `box` must be one of "all", "merge", or "none", not "some".
      i Did you mean "none"?
    Code
      add_zoom(m, "a", label = 1)
    Condition
      Error in `add_zoom()`:
      ! `label` must be a single string or `NA`.

