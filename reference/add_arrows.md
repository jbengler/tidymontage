# Add arrowheads that point at locations

Adds arrowheads that mark locations in the images, such as a vesicle or
a contact site. An arrowhead belongs to an image, not to a channel: it
is drawn at the same place in every panel of that image, in each channel
and in merges and overlaps. Crops and zooms show it wherever its tip
falls inside their region.

## Usage

``` r
add_arrows(montage, name = NULL, size = 2, color = NULL)
```

## Arguments

- montage:

  A
  [`tidymontage()`](https://jbengler.github.io/tidymontage/reference/tidymontage.md)
  object.

- name:

  Name of the set of arrowheads in the data. `NULL` (the default) takes
  the set of the data, if it has only one.

- size:

  Length of an arrowhead in mm.

- color:

  Colour of the arrowheads. `NULL` (the default) picks white or black,
  whichever contrasts with the panel.

## Value

The montage with the arrow step added.

## Details

Each arrowhead is a filled triangle whose tip is at the given position.
All arrowheads point in the same direction, from the lower right to the
upper left at 45 degrees, and have the same size in every panel. By
default they contrast with the panel: white on dark panels, black on
light ones.

The positions come from the data
([`mark_arrows()`](https://jbengler.github.io/tidymontage/reference/mark_arrows.md)),
in sets by name. Calling `add_arrows()` again adds further sets.

## Examples

``` r
if (FALSE) { # \dontrun{
tidymontage(cells) |> add_arrows("vesicles")
} # }
```
