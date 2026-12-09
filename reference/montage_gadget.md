# Mark positions in a gadget

Opens the images of the data in a gadget to place the crop, the zooms
and arrowheads with the mouse. "Copy code" prints the code that builds
the data,
[`montage_data()`](https://jbengler.github.io/tidymontage/reference/montage_data.md)
and the `mark_*()` calls
([`mark_crop()`](https://jbengler.github.io/tidymontage/reference/mark_crop.md),
[`mark_zoom()`](https://jbengler.github.io/tidymontage/reference/mark_crop.md),
[`mark_arrows()`](https://jbengler.github.io/tidymontage/reference/mark_arrows.md)),
and copies it to the clipboard: paste it over the old assignment in the
script. The script stays the record of where everything is; open the
gadget on the data again to change it.

## Usage

``` r
montage_gadget(
  x,
  viewer = shiny::dialogViewer("tidymontage: mark positions", width = 1300, height = 850)
)
```

## Arguments

- x:

  Data from
  [`montage_data()`](https://jbengler.github.io/tidymontage/reference/montage_data.md),
  with or without marks.

- viewer:

  Where to show the gadget, see
  [`shiny::runGadget()`](https://rdrr.io/pkg/shiny/man/runGadget.html).

## Value

The code, invisibly (it is printed already), as a character vector that
prints as code; empty after Cancel.

## Details

Choose what to mark with the Tool menu: the crop, the zooms or
arrowheads. Only marks of that kind can be selected and moved; the
others are dimmed.

The first image is the **master**: regions are added, named, sized and
deleted there, and copied to all images at the same relative position.
Size a region by typing its width and height, or drag a corner of the
selected region: it scales about its centre, so its position stays the
same on all images (hold Shift to keep its aspect ratio). On every
image, including the master, you then move each region by dragging it
and turn it with the handle at the end of its direction line (hold Shift
to turn in steps of 15 degrees), or type its angle. Regions can't be
resized or deleted on the other images, so all images always have the
same regions of the same size. A zoom that follows the crop turns with
it.

Arrowheads are placed per image: with the Arrows tool, a click adds one
to the current set, a click on one removes it.

Images are shown as a composite of all channels in their colours, each
with its contrast stretched between the 0.1 and 99.9 percentiles. Go
from image to image with the numbered buttons (1 is the master; the file
name is shown above the image) or the keys \\\leftarrow\\ and
\\\rightarrow\\. A region that reaches beyond its image, or a zoom
beyond the crop, turns red, as does the image's number, and blocks "Copy
code".

## Examples

``` r
if (FALSE) { # \dontrun{
images <- read_images("cells")

# the script, the first time: data without marks
cells <- montage_data(images)

# "Copy code" prints `cells <- ...`: paste it over the line above, run
# it, and edit it again here whenever needed
# montage_gadget(cells)

tidymontage(cells) |>
  add_crop()
} # }
```
