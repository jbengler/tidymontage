# The data of a montage

Holds what is decided by looking at the images: the images, and where
the crop, the zooms and the arrowheads are on each of them
([`mark_crop()`](https://jbengler.github.io/tidymontage/reference/mark_crop.md),
[`mark_zoom()`](https://jbengler.github.io/tidymontage/reference/mark_crop.md),
[`mark_arrows()`](https://jbengler.github.io/tidymontage/reference/mark_arrows.md)).
[`tidymontage()`](https://jbengler.github.io/tidymontage/reference/tidymontage.md)
makes a figure from it, which only says how to show what the data holds:
one data object can feed several figures.

## Usage

``` r
montage_data(images)
```

## Arguments

- images:

  A data frame of images, usually from
  [`read_images()`](https://jbengler.github.io/tidymontage/reference/read_images.md).
  Must contain the columns `filepath`, `channel` and `img`.

## Value

A `montage_data` object.

## Details

The usual way to mark positions is
[`montage_gadget()`](https://jbengler.github.io/tidymontage/reference/montage_gadget.md):
its "Copy code" prints the whole assignment, `montage_data()` and the
`mark_*()` calls, to paste over the old one. Define `images` above it as
a variable: the printed code repeats the name it was given, and can't
write back the code that made it.

Marks refer to images by their file name (without folder), so file names
must be unique, and each file must hold one image series. Select planes
and project z-stacks before `montage_data()`, or later with dplyr verbs
on the data:
[`filter()`](https://dplyr.tidyverse.org/reference/filter.html),
[`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html),
[`arrange()`](https://dplyr.tidyverse.org/reference/arrange.html) and
[`summarise()`](https://dplyr.tidyverse.org/reference/summarise.html)
work on its images and keep the marks.

## Examples

``` r
if (FALSE) { # \dontrun{
images <- read_images("cells") |>
  dplyr::summarise(img = max(img), .by = c(filepath, channel))

# Data from montage_gadget(cells)
cells <-
  montage_data(images) |>
  mark_crop("crop", width = 40, at = tibble::tribble(
    ~file,           ~x,  ~y,
    "ctrl.ome.tif", 512, 480,
    "ko.ome.tif",   430, 505
  ))

# montage_gadget(cells)

tidymontage(cells) |>
  add_crop("crop")
} # }
```
