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
arrowheads. Only marks of that kind can be selected and changed; the
others are dimmed. Where marks lie on top of each other, the one added
last is on top.

The first image is the **master**: the crop and the zooms are drawn
there by dragging open a rectangle, and copied to all images. A zoom is
drawn rotated with the crop. Scale the selected region by dragging a
corner (hold Shift to keep its aspect ratio): it scales about its
centre, so its position stays the same on all images. Its size is shown
below it. Backspace deletes it. A zoom's name is set on the left.
Regions can't be added, renamed, resized or deleted on the other images,
so all images have the same regions of the same size.

On every image, including the master, you then move each region by
dragging it or with the arrow keys (Shift: 10 pixels), and rotate it
with the handle at the end of its direction line (hold Shift to rotate
in steps of 15 degrees). Whether a zoom rotates with the crop is set per
image, on the left: a zoom that rotates with the crop has no handle of
its own; switched off, it keeps the crop's angle as its own, to rotate
from there.

Arrowheads are placed per image: with the Arrows tool, a click adds one,
a click on one selects it, to drag it or move it with the arrow keys;
Backspace deletes it. The gadget edits one set of arrowheads; other sets
in the data are kept as they are.

Images are shown as a composite of all channels in their colours, each
with its contrast stretched between the 0.1 and 99.9 percentiles. Go
from image to image with the numbered buttons (1 is the master; the file
name is shown above the image), or with the keys \\\leftarrow\\ and
\\\rightarrow\\ while nothing is selected (Esc lets go). A region that
reaches beyond its image, or a zoom beyond the crop, turns red, as does
the image's number, and blocks "Copy code".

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
