# Mark the crop and zooms on the images

Records in the data where the crop and the zooms are on each image.
[`tidymontage()`](https://jbengler.github.io/tidymontage/reference/tidymontage.md)
makes a figure from the data, and
[`add_crop()`](https://jbengler.github.io/tidymontage/reference/add_crop.md)
and
[`add_zoom()`](https://jbengler.github.io/tidymontage/reference/add_zoom.md)
show them there by name. `mark_*()` calls are printed by
[`montage_gadget()`](https://jbengler.github.io/tidymontage/reference/montage_gadget.md),
as part of the code that builds the data; they can also be typed.

## Usage

``` r
mark_crop(data, name, width, height = width, at, units = c("um", "px"))

mark_zoom(
  data,
  name,
  width,
  height = width,
  at,
  units = c("um", "px"),
  follow_crop = TRUE
)
```

## Arguments

- data:

  Data from
  [`montage_data()`](https://jbengler.github.io/tidymontage/reference/montage_data.md).

- name:

  Name of the region. It is the name of the view in the layout, such as
  `view = "crop"`, and must be unique in the data.

- width, height:

  Size of the region. In micrometres by default, which keeps the
  magnification equal even if images have different pixel sizes.

- at:

  Positions: a data frame with one row per image and the columns `file`
  (the file name, without folder), `x` and `y` (the center in pixels)
  and, optionally, `angle` (degrees, counterclockwise; `0` if missing).

- units:

  Units of `width` and `height`: `"um"` (micrometres, needs a known
  pixel size) or `"px"` (pixels).

- follow_crop:

  For zooms: if `TRUE` (the default), the zoom takes the angle of the
  crop on each image, so its box sits square in a rotated crop, and `at`
  has no angles. If `FALSE`, the zoom has angles of its own, in the same
  image coordinates as the crop's.

## Value

The data with the region marked.

## Details

A region has one size for all images, so all panels share the same
magnification; its position and angle are given per image, in `at`. The
data holds at most one crop and any number of zooms. Every zoom must lie
within the crop of each image, and every region within its image.

Positions are the region's **center** in pixels of the full image,
counted from 0 at the left and top edge as in ImageJ / Fiji: the
position Fiji shows for the mouse pointer on an uncalibrated image.
Angles are in degrees, counterclockwise, as Fiji measures the angle of a
line drawn along a structure (*Analyze \> Measure*): the region's width
runs along that line, and its panel shows it upright.

Marking a region again with the same name replaces it.

## Examples

``` r
if (FALSE) { # \dontrun{
cells <-
  montage_data(images) |>
  mark_crop("crop", width = 40, at = tibble::tribble(
    ~file,           ~x,  ~y, ~angle,
    "ctrl.ome.tif", 512, 480,     12,
    "ko.ome.tif",   430, 505,     -5
  )) |>
  mark_zoom("zoom", width = 8, at = tibble::tribble(
    ~file,           ~x,  ~y,
    "ctrl.ome.tif", 530, 470,
    "ko.ome.tif",   441, 520
  ))
} # }
```
