# Crop the images

`add_crop()` shows the crop marked in the data
([`mark_crop()`](https://jbengler.github.io/tidymontage/reference/mark_crop.md))
instead of the full image. Its size is the same for all images, so all
panels share the same magnification; its position and angle come from
the data, per image.

## Usage

``` r
add_crop(
  montage,
  name = NULL,
  width = NULL,
  height = NULL,
  units = NULL,
  angle = NULL
)
```

## Arguments

- montage:

  A
  [`tidymontage()`](https://jbengler.github.io/tidymontage/reference/tidymontage.md)
  object.

- name:

  Name of the crop in the data. `NULL` (the default) takes the crop of
  the data.

- width, height:

  Size of the region, overriding the data's for all images. `NULL` (the
  default) keeps the data's.

- units:

  Units of `width` and `height`: `"um"` (micrometres) or `"px"`
  (pixels). `NULL` (the default) takes the units of the data's region,
  which a side that isn't given keeps.

- angle:

  Rotation in degrees, counterclockwise, overriding the data's angles
  for all images, e.g. `0` to show all regions upright. `NULL` (the
  default) keeps the data's.

## Value

The montage with the crop step added.

## Details

`width`, `height` and `angle` override the data for all images, for fast
iteration in the script: the region keeps each image's center, and a
side that isn't given keeps the data's size. An `angle` also rotates the
zooms that rotate with the crop.

Display ranges are always computed from the full images, so moving a
crop doesn't change brightness. Rotated regions are sampled with
bilinear interpolation, at the original pixel size. All regions must lie
within their images.

## Examples

``` r
if (FALSE) { # \dontrun{
tidymontage(cells) |> add_crop()

# smaller, and upright on all images
tidymontage(cells) |> add_crop(width = 30, angle = 0)
} # }
```
