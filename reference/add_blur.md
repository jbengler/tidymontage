# Smooth images with a Gaussian blur

`add_blur()` smooths the images shown, to reduce noise, typically in
strongly enlarged zooms. It applies a Gaussian filter, as *Process \>
Filters \> Gaussian Blur* does in Fiji, to all images of the chosen
views and channels, so that every condition is treated alike. Display
ranges are still computed from the raw images, so blurred panels stay
comparable with the others; blur flattens bright peaks, so they can look
a little dimmer.

## Usage

``` r
add_blur(montage, sigma, units = c("um", "px"), view = NULL, channel = NULL)
```

## Arguments

- montage:

  A
  [`tidymontage()`](https://jbengler.github.io/tidymontage/reference/tidymontage.md)
  object.

- sigma:

  Standard deviation of the Gaussian, in `units`. `0` switches blurring
  off.

- units:

  Units of `sigma`: `"um"` (micrometres, needs a known pixel size),
  which smooths images with different pixel sizes equally, or `"px"`
  (pixels).

- view, channel:

  Views and channels to blur, e.g. `view = "zoom"`. `NULL` (the default)
  blurs all. Merges show their blurred member channels; choosing a merge
  blurs all its members in that merge.

## Value

The montage with the blur step added.

## Details

Unlike most other steps, a blur changes pixel values. Journals accept it
for display if it is applied to all images that are compared and
reported in the methods (for example "a Gaussian blur with a sigma of
0.05 µm was applied to the insets"). Don't use blurred images for
quantification. The step is part of the montage's recipe, which you can
print to see it.

A montage has one blur setting: calling `add_blur()` again replaces the
earlier one.

## Examples

``` r
if (FALSE) { # \dontrun{
montage |>
  add_zoom(width = 15) |>
  add_blur(sigma = 0.05, view = "zoom")
} # }
```
