# Preview positions of crops and zooms

Shows the full images with pixel coordinates, as
[`mark_crop()`](https://jbengler.github.io/tidymontage/reference/mark_crop.md)
and
[`mark_zoom()`](https://jbengler.github.io/tidymontage/reference/mark_crop.md)
take them: axes below and to the right of each image and faint grid
lines, counted from 0 at the top-left corner as in ImageJ / Fiji. The
crop and zooms of the montage are outlined and labelled, which also
shows their size. To move them, use
[`montage_gadget()`](https://jbengler.github.io/tidymontage/reference/montage_gadget.md).

## Usage

``` r
preview_positions(montage, ...)
```

## Arguments

- montage:

  A
  [`tidymontage()`](https://jbengler.github.io/tidymontage/reference/tidymontage.md)
  object.

- ...:

  Conditions that pick images, as in
  [`dplyr::filter()`](https://dplyr.tidyverse.org/reference/filter.html),
  e.g. `mutant == "I56A"`.

## Value

A montage with the coordinates. Print it to see them.

## Details

One image is shown per block of the montage (the columns mapped to `x`
and `y`, e.g. one per condition). The merge is shown if the montage has
one, otherwise the first channel.

## Examples

``` r
if (FALSE) { # \dontrun{
montage |> preview_positions()
montage |> preview_positions(mutant == "I56A")
} # }
```
