# Mark arrowheads on the images

Records in the data where arrowheads point to, such as vesicles or
contact sites.
[`add_arrows()`](https://jbengler.github.io/tidymontage/reference/add_arrows.md)
shows them in a figure by name. Like the other `mark_*()` calls,
`mark_arrows()` calls are printed by
[`montage_gadget()`](https://jbengler.github.io/tidymontage/reference/montage_gadget.md)
and can also be typed. Marking a set again with the same name replaces
it.

## Usage

``` r
mark_arrows(data, name, at)
```

## Arguments

- data:

  Data from
  [`montage_data()`](https://jbengler.github.io/tidymontage/reference/montage_data.md).

- name:

  Name of the set of arrowheads, used by
  [`add_arrows()`](https://jbengler.github.io/tidymontage/reference/add_arrows.md).

- at:

  Positions of the arrow tips: a data frame with the columns `file` (the
  file name, without folder), `x` and `y` (in pixels of the full image,
  counted from 0 as in ImageJ / Fiji). Any number of rows per image;
  images without a row get no arrowheads.

## Value

The data with the arrowheads marked.

## Examples

``` r
if (FALSE) { # \dontrun{
cells <-
  montage_data(images) |>
  mark_arrows("vesicles", at = tibble::tribble(
    ~file,           ~x,  ~y,
    "ctrl.ome.tif", 498, 431,
    "ctrl.ome.tif", 552, 402,
    "ko.ome.tif",   418, 520
  ))
} # }
```
