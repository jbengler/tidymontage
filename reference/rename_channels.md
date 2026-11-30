# Rename channels and views in the figure

`rename_channels()` and `rename_views()` change the names shown in the
figure: headers, the labels of hero side panels, the colour legend and
previews. They don't change the channels and views themselves, so all
other steps keep referring to them by their original names, before or
after the rename in the pipe. Typically, channels keep the fluorophore
names from the microscope metadata in code, and the figure shows what
was stained: `rename_channels(DAPI = "DNA", Cy3 = "Tom20")`.

## Usage

``` r
rename_channels(montage, ...)

rename_views(montage, ...)
```

## Arguments

- montage:

  A
  [`tidymontage()`](https://jbengler.github.io/tidymontage/reference/tidymontage.md)
  object.

- ...:

  Name-value pairs: the original name of a channel or view, and the name
  to show. Write names with spaces as strings or in backticks, e.g.
  `"Alexa Fluor 488" = "Tom20"`.

## Value

The montage with the rename step added.

## Details

Calling them again adds to earlier renames; a later rename of the same
channel or view wins. Merges and overlays are channels too, and can be
renamed like any other.

## Examples

``` r
if (FALSE) { # \dontrun{
montage |>
  add_merge(Cy3, "Alexa Fluor 488", DAPI) |>
  rename_channels(Cy3 = "Tom20", "Alexa Fluor 488" = "HA", DAPI = "DNA", merge = "Merge") |>
  rename_views(crop = "Overview", zoom = "Inset")
} # }
```
