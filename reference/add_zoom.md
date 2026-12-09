# Add a blow-up of a region

`add_zoom()` adds a zoom marked in the data
([`mark_zoom()`](https://jbengler.github.io/tidymontage/reference/mark_crop.md))
as a new view of the montage: an enlarged region of each image, shown as
panels of their own. Map `view` to `x` or `y` in the layout to show them
next to the main panels, or choose them with
`layout_grid(view = "zoom")`. A box marks the region on the main panels.

## Usage

``` r
add_zoom(
  montage,
  name = NULL,
  width = NULL,
  height = NULL,
  units = NULL,
  angle = NULL,
  box = c("all", "merge", "none"),
  label = NULL
)
```

## Arguments

- montage:

  A
  [`tidymontage()`](https://jbengler.github.io/tidymontage/reference/tidymontage.md)
  object.

- name:

  Name of the zoom in the data, which is also the name of its view.
  `NULL` (the default) takes the zoom of the data, if it has only one.

- width, height:

  Size of the region, overriding the data's for all images. `NULL` (the
  default) keeps the data's.

- units:

  Units of `width` and `height`: `"um"` (micrometres) or `"px"`
  (pixels). `NULL` (the default) takes the units of the data's region,
  which a side that isn't given keeps.

- angle:

  Rotation in degrees, counterclockwise, overriding the data's angles
  for all images. `NULL` (the default) keeps the data's: on each image,
  the zoom's own angle, or the crop's where the zoom has none
  ([`mark_zoom()`](https://jbengler.github.io/tidymontage/reference/mark_crop.md)).

- box:

  Where to draw the box that marks the region on the main panels: on
  `"all"` panels, only on `"merge"` panels, or `"none"`.

- label:

  Label shown in the box and in the zoom panels. By default the number
  of the zoom if the montage has several, otherwise none. A string sets
  your own label; `NA` shows none.

## Value

The montage with the zoom step added.

## Details

As for
[`add_crop()`](https://jbengler.github.io/tidymontage/reference/add_crop.md),
the size is the same for all images, so all blow-ups share one
magnification, and `width`, `height` and `angle` override the data for
all images. With
[`add_crop()`](https://jbengler.github.io/tidymontage/reference/add_crop.md),
every zoom must lie within the crop of each image; a zoom reaching
beyond it is an error.

Call `add_zoom()` again for more zooms. With two or more, they are
numbered in the order they were added: the number is shown in the
top-left corner of each box and of each panel of that zoom.

## Examples

``` r
if (FALSE) { # \dontrun{
tidymontage(cells) |>
  add_crop() |>
  add_zoom("zoom") |>
  adjust_layout(x = channel, y = view)

# two numbered zooms
tidymontage(cells) |>
  add_zoom("synapse") |>
  add_zoom("soma")
} # }
```
