# Changelog

## tidymontage (development version)

- [`save_montage()`](https://jbengler.github.io/tidymontage/reference/save_montage.md)
  returns the montage visibly, so a pipe that ends in it saves and draws
  the montage, as in tidyplots.

- [`adjust_size()`](https://jbengler.github.io/tidymontage/reference/adjust_size.md)
  and
  [`tidymontage()`](https://jbengler.github.io/tidymontage/reference/tidymontage.md):
  a side that isn’t given is now free, so `adjust_size(width = 200)`
  sets the width. Before, the other side came from the 90 mm default,
  and often limited the grid instead.

- [`lut()`](https://jbengler.github.io/tidymontage/reference/lut.md)
  gains `black = TRUE`, which fades a colormap in from black over the
  lowest tenth of the display range, for a black background with viridis
  and similar maps.

- Breaking: positions of crops, zooms and arrowheads are now data.
  [`montage_data()`](https://jbengler.github.io/tidymontage/reference/montage_data.md)
  holds the images and these marks,
  [`mark_crop()`](https://jbengler.github.io/tidymontage/reference/mark_crop.md),
  [`mark_zoom()`](https://jbengler.github.io/tidymontage/reference/mark_crop.md)
  and
  [`mark_arrows()`](https://jbengler.github.io/tidymontage/reference/mark_arrows.md)
  record them per image (centers in pixels, counted from 0 as in Fiji,
  sizes in micrometres), and the new
  [`montage_gadget()`](https://jbengler.github.io/tidymontage/reference/montage_gadget.md)
  places them with the mouse and prints that code.
  [`tidymontage()`](https://jbengler.github.io/tidymontage/reference/tidymontage.md)
  takes only
  [`montage_data()`](https://jbengler.github.io/tidymontage/reference/montage_data.md).
  [`add_crop()`](https://jbengler.github.io/tidymontage/reference/add_crop.md),
  [`add_zoom()`](https://jbengler.github.io/tidymontage/reference/add_zoom.md)
  and
  [`add_arrows()`](https://jbengler.github.io/tidymontage/reference/add_arrows.md)
  show the marks by name; their `center`, `center_units` and `at`
  arguments are gone, and `width`, `height` and `angle` override the
  data for all images. The data holds one crop; every zoom lies within
  it, and every region within its image: a region beyond the image is
  now an error instead of being moved inside. A zoom rotates with the
  crop on every image where it has no angle of its own (`NA`).
  [`preview_positions()`](https://jbengler.github.io/tidymontage/reference/preview_positions.md)
  shows pixel coordinates. dplyr’s
  [`filter()`](https://dplyr.tidyverse.org/reference/filter.html),
  [`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html),
  [`arrange()`](https://dplyr.tidyverse.org/reference/arrange.html) and
  [`summarise()`](https://dplyr.tidyverse.org/reference/summarise.html)
  work on the data’s images and keep the marks.

- A zoom that reaches beyond the crop is now an error instead of a
  warning (which left the zoom’s box out in the affected images). It is
  checked for every image, also with `box = "none"` and for rotated
  crops and zooms.

- `add_overlay()` is now
  [`add_overlap()`](https://jbengler.github.io/tidymontage/reference/add_overlap.md),
  which says what it shows: where channels overlap. Its default name,
  the legend entry and the
  [`get_panels()`](https://jbengler.github.io/tidymontage/reference/get_panels.md)
  column are `overlap` as well.

- New
  [`add_blur()`](https://jbengler.github.io/tidymontage/reference/add_blur.md)
  smooths chosen views or channels with a Gaussian filter, for example
  strongly enlarged zooms. It treats all conditions alike, keeps display
  ranges from the raw images, and is part of the printed recipe.

- New
  [`rename_channels()`](https://jbengler.github.io/tidymontage/reference/rename_channels.md)
  and
  [`rename_views()`](https://jbengler.github.io/tidymontage/reference/rename_channels.md)
  change the names shown in the figure (headers, side panel labels,
  legend, previews), for example fluorophores to the stained proteins.
  Steps keep using the original names.

- Channel names can be given as strings in every verb, as well as bare
  or in backticks: `add_merge("Cy3", "Alexa Fluor 488")`,
  `panel(channel = "merge")`, `adjust_layout(channel = DAPI)`.

- Grid rows and columns can differ in shape: panels in a row share a
  height and panels in a column a width, instead of all panels sharing
  one shape. For example, a row of square crops can sit above a row of
  flat zoom strips (`y = view`), or images of another shape can fill a
  row of their own. Shapes that don’t line up still give an error, now
  naming a panel.

- `layout_hero(stack = TRUE)` stacks the side panels so that each is as
  long as the hero’s edge: strips below the hero as wide as the hero, or
  beside it as high as the hero. Side panels can have another shape than
  the hero, for example a flat zoom of each channel under a big merge.

- Rotated crops and zooms:
  [`add_crop()`](https://jbengler.github.io/tidymontage/reference/add_crop.md)
  and
  [`add_zoom()`](https://jbengler.github.io/tidymontage/reference/add_zoom.md)
  take an `angle`, in degrees counterclockwise as Fiji measures lines,
  or an `angle` column in `center` for an angle per image. Rotated
  regions are shown upright and sampled with bilinear interpolation.
  Zooms take the angle of the crop unless given one. Zoom boxes,
  arrowheads and
  [`preview_positions()`](https://jbengler.github.io/tidymontage/reference/preview_positions.md)
  follow the rotation.
  [`get_panels()`](https://jbengler.github.io/tidymontage/reference/get_panels.md)
  has a new `angle` column.

- Several zooms per image: call
  [`add_zoom()`](https://jbengler.github.io/tidymontage/reference/add_zoom.md)
  again for each. With two or more, zooms are numbered in the order they
  were added: the number is shown in the top-left corner of each box and
  each zoom panel, and the views are named `"zoom 1"`, `"zoom 2"`, … A
  new `label` argument sets your own label or turns it off.
  [`preview_positions()`](https://jbengler.github.io/tidymontage/reference/preview_positions.md)
  outlines all zooms.

- New
  [`tidymontage_options()`](https://jbengler.github.io/tidymontage/reference/tidymontage_options.md)
  sets session-wide defaults for the size box, its units and the gap,
  like `tidyplots_options()`.

- New
  [`add_arrows()`](https://jbengler.github.io/tidymontage/reference/add_arrows.md)
  marks locations with arrowheads. They belong to an image and are drawn
  in all of its panels: each channel, merges, overlaps, crops and zooms.

- New [`lut()`](https://jbengler.github.io/tidymontage/reference/lut.md)
  colours channels and overlaps with a colormap such as magma or
  viridis, in
  [`adjust_colors()`](https://jbengler.github.io/tidymontage/reference/adjust_colors.md)
  and `add_overlap(color = )`. In merges, such channels use their
  original colour.
  [`add_color_legend()`](https://jbengler.github.io/tidymontage/reference/add_color_legend.md)
  shows them as colour bars labelled with the display range
  (`ranges = TRUE`).

- Initial CRAN submission.
