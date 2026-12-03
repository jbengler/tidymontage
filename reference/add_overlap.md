# Show where channels overlap

Adds a panel that shows where channels coincide: a single-colour image
that is bright only where all member channels are bright. It is computed
as the minimum of the members' display-scaled intensities (0 to 1 within
their display ranges), so it is "as bright as the weakest channel". Like
a merge, an overlap is a new, virtual channel that can be placed in the
layout like any other channel.

## Usage

``` r
add_overlap(montage, ..., name = "overlap", color = "white", threshold = NULL)
```

## Arguments

- montage:

  A
  [`tidymontage()`](https://jbengler.github.io/tidymontage/reference/tidymontage.md)
  object.

- ...:

  Channels to merge, as bare names or strings. Use backticks or strings
  for names with spaces, e.g. `` `Alexa Fluor 488` ``.

- name:

  Name of the overlap, as it appears in the layout and in labels.

- color:

  Colour of the overlap. `"black"` shows it inverted, as dark signal on
  white. A colormap made with
  [`lut()`](https://jbengler.github.io/tidymontage/reference/lut.md),
  such as `lut("inferno")`, colours the overlap by its strength.

- threshold:

  Optional threshold between 0 and 1 on the overlap intensity: pixels
  below it are shown as background. `NULL` (the default) shows the
  overlap as it is.

## Value

The montage with the overlap step added.

## Details

The overlap keeps the 0-1 scale it inherits and is not stretched again,
so a faint overlap looks faint. Because it depends on the display
ranges, keep them linked (the default of
[`adjust_exposure()`](https://jbengler.github.io/tidymontage/reference/adjust_exposure.md))
when comparing conditions.

## Examples

``` r
if (FALSE) { # \dontrun{
montage |>
  add_overlap(GFP, Cy3, color = "yellow")
} # }
```
