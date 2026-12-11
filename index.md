# tidymontage

The goal of tidymontage is to streamline the creation of
publication-ready microscopy figure montages. It is a sibling of
[tidyplots](https://github.com/jbengler/tidyplots): a tidy data frame of
images goes in, montage components are added with pipeable verbs, and a
figure of exact physical size comes out, ready to be placed next to
tidyplots with [tidylayouts](https://github.com/jbengler/tidylayouts).

## Installation

You can install the development version of tidymontage from
[GitHub](https://github.com/jbengler/tidymontage) with:

``` r

# install.packages("pak")
pak::pak("jbengler/tidymontage")
```

tidymontage is experimental: functions and arguments may still change.

## Getting started

The examples below use the microscope exports in `demo_images/`. They
are not part of the package (too large), so run them from a local
checkout that has the folder.

### Microscope files

tidymontage reads TIFF and OME-TIFF. Convert files in microscope formats
(CZI, ND2, LIF, OIR, VSI, …) to OME-TIFF first, with Fiji: the article
[Getting your images
in](https://jbengler.github.io/tidymontage/articles/getting-images-in.html)
shows how, file by file or with a macro for whole folders.

### How an analysis starts

Every analysis starts the same way: read the images and describe the
experiment with dplyr, wrap them in
[`montage_data()`](https://jbengler.github.io/tidymontage/reference/montage_data.md),
and mark where the crop, the zooms and the arrowheads go with
[`montage_gadget()`](https://jbengler.github.io/tidymontage/reference/montage_gadget.md):

``` r

library(tidymontage)
library(dplyr)
library(tidyr)

targets <- tribble(
  ~channel,          ~target,
  "Cy3",             "HA-BCL-xL",
  "Alexa Fluor 488", "eGFP-L6",
  "DAPI",            "nuclei"
)

images <- read_images(list.files("demo_images", "\\.ome\\.tif$", full.names = TRUE)) |>
  mutate(mutant = if_else(grepl("I56A", filepath), "I56A", "L59A")) |>
  left_join(targets, by = "channel")

fig <- montage_data(images)
```

``` r

montage_gadget(fig)
```

- `images` is a tibble with **one row per image**. The experiment is
  described in ordinary columns: here the mutant, taken from the file
  name, and the stained protein, joined from a lookup table by channel
  (see [The data model](#the-data-model)).
- `fig` is the data of the figure: the images, and where the crop, the
  zooms and the arrowheads are on each of them.
- [`montage_gadget()`](https://jbengler.github.io/tidymontage/reference/montage_gadget.md)
  opens the images to place these marks with the mouse. “Copy code”
  prints the code that builds `fig` with its marks; paste it over
  `fig <- montage_data(images)`, so the script stays the record of where
  everything is (see [Where crops, zooms and arrowheads
  are](#where-crops-zooms-and-arrowheads-are-the-data)).

Every figure then starts from `fig`.

### A first montage

Here two cells, one per mutant, become one column each, with their
channels as rows. Display ranges are **linked per channel**, so the
brightness of both mutants can be compared:

``` r

fig |>
  tidymontage(x = mutant)
```

![](reference/figures/README-first.png)

The rest of this README first looks at the data model, the tibble of
images, and then at what
[`tidymontage()`](https://jbengler.github.io/tidymontage/reference/tidymontage.md)
can do with it.

## The data model

### One row per image

[`read_images()`](https://jbengler.github.io/tidymontage/reference/read_images.md)
takes files or directories and returns a long tibble with one row per
image: per file, channel, z-slice and time point. The `img` column holds
lazy references to **greyscale** images; no pixels are read at this
point. Colours are only applied when a montage is drawn.

``` r

all_images <- read_images("demo_images")
all_images
#> # A tibble: 34 × 20
#>    filepath  series channel_index channel     z     t     img color channel_name fluor size_x size_y
#>    <chr>      <int>         <int> <chr>   <int> <int>   <img> <chr> <chr>        <chr>  <int>  <int>
#>  1 demo_ima…      1             1 Cy3         1     1  page 1 #FF0… Ch2-T1       Cy3     1796   1796
#>  2 demo_ima…      1             2 Alexa …     1     1  page 2 #00F… Ch1-T2       Alex…   1796   1796
#>  3 demo_ima…      1             3 DAPI        1     1  page 3 #FFF… Ch1-T3       DAPI    1796   1796
#>  4 demo_ima…      1             1 Cy3         1     1  page 1 #FF0… Ch2-T1       Cy3     1796   1796
#>  5 demo_ima…      1             2 Alexa …     1     1  page 2 #00F… Ch1-T2       Alex…   1796   1796
#>  6 demo_ima…      1             3 DAPI        1     1  page 3 #FFF… Ch1-T3       DAPI    1796   1796
#>  7 demo_ima…      1             1 Alexa …     1     1  page 1 #FF0… AF647-T1     Alex…   2024   2024
#>  8 demo_ima…      1             1 Alexa …     2     1  page 5 #FF0… AF647-T1     Alex…   2024   2024
#>  9 demo_ima…      1             1 Alexa …     3     1  page 9 #FF0… AF647-T1     Alex…   2024   2024
#> 10 demo_ima…      1             1 Alexa …     4     1 page 13 #FF0… AF647-T1     Alex…   2024   2024
#> # ℹ 24 more rows
#> # ℹ 8 more variables: size_z <int>, size_t <int>, bit_depth <int>, pixel_size <dbl>,
#> #   pixel_unit <chr>, z_step <dbl>, meta_source <chr>, pixel_size_source <chr>
```

How many images does each file contribute, and where did the metadata
come from?

``` r

all_images |>
  count(file = basename(filepath), meta_source, pixel_size_source, name = "images")
#> # A tibble: 3 × 4
#>   file                                                          meta_source pixel_size_source images
#>   <chr>                                                         <chr>       <chr>              <int>
#> 1 Cos7_eGFP-hL6-I56A_HA-hBCL-xL_63x_2019_12_20__12_23_13.ome.t… ome-xml     ome-xml                3
#> 2 Cos7_eGFP-hL6-L59A_HA-hBCL-xL_63x_2019_12_20__12_29_05.ome.t… ome-xml     ome-xml                3
#> 3 DIV14Actin-01-Airyscan Processing-02.tif                      imagej      imagej                28
```

Channel labels, colours and calibration come straight from the
microscope metadata:

``` r

all_images |>
  filter(grepl("Airyscan", filepath), z == 1) |>
  select(channel, channel_name, color, size_x, size_z, pixel_size, z_step)
#> # A tibble: 4 × 7
#>   channel         channel_name color   size_x size_z pixel_size z_step
#>   <chr>           <chr>        <chr>    <int>  <int>      <dbl>  <dbl>
#> 1 Alexa Fluor 647 AF647-T1     #FF00FF   2024      7     0.0707    1.8
#> 2 Alexa Fluor 555 AF555-T2     #FF0000   2024      7     0.0707    1.8
#> 3 Alexa Fluor 488 AF488-T3     #00FF33   2024      7     0.0707    1.8
#> 4 Hoechst 33258   H3258-T4     #0000FF   2024      7     0.0707    1.8
```

### Select images with `filter()`

Every row is an image, and any selection of rows can be shown with
[`tidymontage()`](https://jbengler.github.io/tidymontage/reference/tidymontage.md).
Here four z-slices of one channel, with the slices as columns. All
slices share one display range, so the dimmer slices really have less
signal:

``` r

stack <- all_images |> filter(grepl("Airyscan", filepath))

stack |>
  filter(channel == "Alexa Fluor 488", z %in% c(1, 3, 5, 7)) |>
  montage_data() |>
  tidymontage(x = z)
```

![](reference/figures/README-zslices.png)

A single z-slice of all channels:

``` r

stack |>
  filter(z == 4) |>
  montage_data() |>
  tidymontage()
```

![](reference/figures/README-filter-slice.png)

### Project with `summarise()`

A maximum projection is a
[`summarise()`](https://dplyr.tidyverse.org/reference/summarise.html)
per channel. The result is still lazy: `max of 7` is a recipe that is
computed, plane by plane, only when the pixels are needed.

``` r

projected <- stack |>
  summarise(img = max(img), .by = c(filepath, channel, color))
projected
#> # A tibble: 4 × 4
#>   filepath                                             channel         color        img
#>   <chr>                                                <chr>           <chr>      <img>
#> 1 demo_images/DIV14Actin-01-Airyscan Processing-02.tif Alexa Fluor 647 #FF00FF max of 7
#> 2 demo_images/DIV14Actin-01-Airyscan Processing-02.tif Alexa Fluor 555 #FF0000 max of 7
#> 3 demo_images/DIV14Actin-01-Airyscan Processing-02.tif Alexa Fluor 488 #00FF33 max of 7
#> 4 demo_images/DIV14Actin-01-Airyscan Processing-02.tif Hoechst 33258   #0000FF max of 7
```

``` r

tidymontage(montage_data(projected))
```

![](reference/figures/README-project-montage.png)

Projections can be restricted to part of the stack, just by filtering
first:

``` r

stack |>
  filter(z %in% 3:5) |>
  summarise(img = max(img), .by = channel)
#> # A tibble: 4 × 2
#>   channel              img
#>   <chr>              <img>
#> 1 Alexa Fluor 647 max of 3
#> 2 Alexa Fluor 555 max of 3
#> 3 Alexa Fluor 488 max of 3
#> 4 Hoechst 33258   max of 3
```

[`max()`](https://rdrr.io/r/base/Extremes.html),
[`min()`](https://rdrr.io/r/base/Extremes.html) and
[`mean()`](https://rdrr.io/r/base/mean.html) are available. Several
projections side by side are just several summaries, and
[`pivot_longer()`](https://tidyr.tidyverse.org/reference/pivot_longer.html)
turns them back into rows:

``` r

projections <- stack |>
  filter(channel == "Hoechst 33258") |>
  summarise(max = max(img), mean = mean(img), min = min(img), .by = c(filepath, channel, color)) |>
  pivot_longer(c(max, mean, min), names_to = "projection", values_to = "img")
projections
#> # A tibble: 3 × 5
#>   filepath                                             channel       color   projection       img
#>   <chr>                                                <chr>         <chr>   <chr>          <img>
#> 1 demo_images/DIV14Actin-01-Airyscan Processing-02.tif Hoechst 33258 #0000FF max         max of 7
#> 2 demo_images/DIV14Actin-01-Airyscan Processing-02.tif Hoechst 33258 #0000FF mean       mean of 7
#> 3 demo_images/DIV14Actin-01-Airyscan Processing-02.tif Hoechst 33258 #0000FF min         min of 7
```

``` r

tidymontage(montage_data(projections), x = projection)
```

![](reference/figures/README-compare-montage.png)

All three projections are images of the same channel, so they share one
display range: the minimum projection really is that dim. To stretch
each one on its own, unlink them on purpose with
`adjust_exposure(.by = c(channel, projection))`.

### Describe the experiment with `mutate()` and joins

Conditions, targets or anything else are ordinary columns. At the start,
the mutant came from the file name with
[`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html), and the
stained protein from a lookup table with
[`left_join()`](https://dplyr.tidyverse.org/reference/mutate-joins.html):

``` r

images |> select(mutant, channel, target, color, img)
#> # A tibble: 6 × 5
#>   mutant channel         target    color      img
#>   <chr>  <chr>           <chr>     <chr>    <img>
#> 1 I56A   Cy3             HA-BCL-xL #FF00FF page 1
#> 2 I56A   Alexa Fluor 488 eGFP-L6   #00FF00 page 2
#> 3 I56A   DAPI            nuclei    #FFFFFF page 3
#> 4 L59A   Cy3             HA-BCL-xL #FF00FF page 1
#> 5 L59A   Alexa Fluor 488 eGFP-L6   #00FF00 page 2
#> 6 L59A   DAPI            nuclei    #FFFFFF page 3
```

Columns like `target` can be used in the montage right away:

``` r

images |>
  filter(target != "nuclei") |>
  montage_data() |>
  tidymontage(x = mutant, y = target)
```

![](reference/figures/README-describe-montage.png)

The `color` column holds the default colour of each image, so changing
it is a [`mutate()`](https://dplyr.tidyverse.org/reference/mutate.html)
as well. Nothing is re-read: colour is only used when images are drawn.
(Within a montage,
[`adjust_colors()`](https://jbengler.github.io/tidymontage/reference/adjust_colors.md)
does the same.)

``` r

images |>
  filter(mutant == "I56A") |>
  mutate(color = case_match(channel, "Cy3" ~ "#E69F00", "Alexa Fluor 488" ~ "#56B4E9", "DAPI" ~ "#FFFFFF")) |>
  montage_data() |>
  tidymontage(x = target)
#> Warning: There was 1 warning in `mutate()`.
#> ℹ In argument: `color = case_match(...)`.
#> Caused by warning:
#> ! `case_match()` was deprecated in dplyr 1.2.0.
#> ℹ Please use `recode_values()` instead.
```

![](reference/figures/README-recolor.png)

### Things that are refused

Images only support operations that make sense for images:

``` r

# summing intensities across images is not a projection
stack |> summarise(img = sum(img), .by = channel)
#> Error in `summarise()`:
#> ℹ In argument: `img = sum(img)`.
#> ℹ In group 1: `channel = "Alexa Fluor 647"`.
#> Caused by error:
#> ! `sum()` is not supported for images.
#> ℹ Use `max()`, `min()` or `mean()` to project images.

# images have no natural order
stack |> arrange(img)
#> Error:
#> ! Images can't be sorted.

# projecting images of different sizes (2024 x 2024 and 1796 x 1796 pixels)
all_images |> summarise(img = max(img), .by = channel_index)
#> Error in `summarise()`:
#> ℹ In argument: `img = max(img)`.
#> ℹ In group 1: `channel_index = 1`.
#> Caused by error:
#> ! Can't compute `max()` of images with different sizes.
```

## Build a montage

Like `tidyplot()` in tidyplots,
[`tidymontage()`](https://jbengler.github.io/tidymontage/reference/tidymontage.md)
takes the mapping: columns mapped to `x` and `y` (here `mutant`) arrange
blocks of panels, and the **layout** arranges the channels and views
within them. The default grid puts the channels on the free axis:

``` r

fig |>
  tidymontage(x = mutant)
```

![](reference/figures/README-montage-grid.png)

``` r

fig |>
  tidymontage(y = mutant)
```

![](reference/figures/README-unnamed-chunk-2.png)

From there on, `add_*()` and `adjust_*()` verbs decide everything about
display: merges, colours, display ranges, crops, zooms and scale bars.

### Merges

[`add_merge()`](https://jbengler.github.io/tidymontage/reference/add_merge.md)
adds a merge of channels as a virtual channel. It takes its place in the
layout like any other channel. Mapping `channel` (or a column determined
by it, such as `target`) yourself overrides where the layout puts it:

``` r

fig |>
  tidymontage(x = target, y = mutant) |>
  add_merge(Cy3, `Alexa Fluor 488`, DAPI, name = "merge")
```

![](reference/figures/README-montage-merge.png)

Channel names with spaces can be written in backticks, as above, or as
strings: `add_merge("Cy3", "Alexa Fluor 488", "DAPI")` does the same.
This holds for all verbs that take channels.

Channels are blended additively, each with its own colour and linked
display range. Member channels don’t need panels of their own, and
several merges are possible:

``` r

fig |>
  tidymontage(x = c(mutant, channel), channel = c("proteins", "all")) |>
  add_merge(Cy3, `Alexa Fluor 488`, name = "proteins") |>
  add_merge(Cy3, `Alexa Fluor 488`, DAPI, name = "all")
```

![](reference/figures/README-montage-merge-only.png)

Display ranges are **linked per channel** by default: both mutants share
one range per channel, so their brightness can be compared.
[`adjust_exposure()`](https://jbengler.github.io/tidymontage/reference/adjust_exposure.md)
changes the percentiles or sets values, and
[`adjust_colors()`](https://jbengler.github.io/tidymontage/reference/adjust_colors.md)
overrides the colours from the metadata:

``` r

montage <- projected |>
  montage_data() |>
  tidymontage() |>
  adjust_colors(`Hoechst 33258` = "#56B4E9") |>
  adjust_exposure(min = "p0.1", max = "p99.8") |>
  add_merge(`Alexa Fluor 647`, `Alexa Fluor 555`, `Alexa Fluor 488`, `Hoechst 33258`)
montage
```

![](reference/figures/README-montage-row.png)

### Overlaps: where channels coincide

[`add_overlap()`](https://jbengler.github.io/tidymontage/reference/add_overlap.md)
adds a panel that is bright only where all of its channels are bright,
in a single colour. It is the minimum of the channels’ display- scaled
intensities, so it is as bright as the weakest channel and isn’t
stretched again: a faint overlap looks faint.

``` r

fig |>
  tidymontage(x = mutant, channel = c("merge", "overlap")) |>
  add_merge(Cy3, `Alexa Fluor 488`) |>
  add_overlap(Cy3, `Alexa Fluor 488`, color = "yellow") |>
  add_color_legend()
```

![](reference/figures/README-overlap.png)

### Black channels: dark signal on white

A channel coloured black is shown inverted: dark signal on a white
background, with a thin frame. Merges always stay on black: there, black
channels use their original colour from the metadata, and `colors` in
[`add_merge()`](https://jbengler.github.io/tidymontage/reference/add_merge.md)
colours members differently in the merge only. Here both proteins are
black on their own, and the merge shows Cy3 in its original magenta and
Alexa Fluor 488 in yellow:

``` r

fig |>
  tidymontage(x = mutant, channel = c("Cy3", "Alexa Fluor 488", "merge")) |>
  adjust_colors(Cy3 = "black", `Alexa Fluor 488` = "black") |>
  add_merge(Cy3, `Alexa Fluor 488`, colors = c(`Alexa Fluor 488` = "yellow")) |>
  add_color_legend()
```

![](reference/figures/README-ink.png)

### Colormaps

Instead of a single colour,
[`lut()`](https://jbengler.github.io/tidymontage/reference/lut.md)
colours a channel with a colormap such as magma or viridis. Perceptually
uniform maps show differences in intensity more faithfully, which helps
with quantitative images. Overlaps can use a colormap too. Merges need
single colours, so there, colormap channels use their original colour,
like black channels do. The legend shows colormaps as colour bars,
labelled with the display range:

``` r

fig |>
  tidymontage(x = mutant, channel = c("Cy3", "overlap", "merge")) |>
  adjust_colors(Cy3 = lut("magma")) |>
  add_overlap(Cy3, `Alexa Fluor 488`, color = lut("viridis")) |>
  add_merge(Cy3, `Alexa Fluor 488`) |>
  add_color_legend()
```

![](reference/figures/README-colormaps.png)

Some maps, such as viridis, start at a colour instead of black, so the
background is tinted. `black = TRUE` fades the map in from black over
the lowest tenth of the display range and leaves the rest unchanged:

``` r

images |>
  filter(channel == "Cy3") |>
  montage_data() |>
  tidymontage(x = mutant) |>
  adjust_colors(Cy3 = lut("viridis", black = TRUE)) |>
  add_color_legend()
```

![](reference/figures/README-colormaps-black.png)

### Where crops, zooms and arrowheads are: the data

Where a crop, a zoom or an arrowhead sits on each image is decided by
looking at the images, not by the figure, so it is part of the **data**.
[`montage_data()`](https://jbengler.github.io/tidymontage/reference/montage_data.md)
holds the images and these marks, and
[`montage_gadget()`](https://jbengler.github.io/tidymontage/reference/montage_gadget.md)
places them with the mouse: on the first image (the master), draw the
crop and the zooms by dragging open a rectangle, then move and rotate
them on every image. “Copy code” prints the code that builds the data,
to paste into the script:

``` r

fig <- montage_data(images)
montage_gadget(fig)
```

![The gadget with the Crop tool: the crop selected, with corner handles
to scale it, a handle to rotate it, and its size below
it.](reference/figures/README-gadget-crop.jpg)

The Tool menu switches between the crop, the zooms and arrowheads; marks
of the other tools are dimmed. A selected mark is moved by dragging it
or with the arrow keys, and Backspace deletes it. Here the Zoom tool,
with the selected zoom’s name on the left, and whether it rotates with
the crop on this image:

![The gadget with the Zoom tool: one of three zooms selected, with its
name and the option to rotate with the crop on the left, and the crop
dimmed.](reference/figures/README-gadget-zoom.jpg)

``` r

# Data from montage_gadget(fig)
fig <-
  montage_data(images) |>
  mark_crop("crop", width = 60, at = tibble::tribble(
    ~file,                                                             ~x,  ~y,
    "Cos7_eGFP-hL6-I56A_HA-hBCL-xL_63x_2019_12_20__12_23_13.ome.tif", 844, 718,
    "Cos7_eGFP-hL6-L59A_HA-hBCL-xL_63x_2019_12_20__12_29_05.ome.tif", 754, 988
  )) |>
  mark_zoom("zoom", width = 15, at = tibble::tribble(
    ~file,                                                             ~x,  ~y,
    "Cos7_eGFP-hL6-I56A_HA-hBCL-xL_63x_2019_12_20__12_23_13.ome.tif", 898, 718,
    "Cos7_eGFP-hL6-L59A_HA-hBCL-xL_63x_2019_12_20__12_29_05.ome.tif", 718, 862
  )) |>
  mark_zoom("zoom 2", width = 15, at = tibble::tribble(
    ~file,                                                             ~x,   ~y,
    "Cos7_eGFP-hL6-I56A_HA-hBCL-xL_63x_2019_12_20__12_23_13.ome.tif", 718,  988,
    "Cos7_eGFP-hL6-L59A_HA-hBCL-xL_63x_2019_12_20__12_29_05.ome.tif", 934, 1114
  )) |>
  mark_zoom("tilted", width = 10, height = 25, at = tibble::tribble(
    ~file,                                                             ~x,  ~y, ~angle,
    "Cos7_eGFP-hL6-I56A_HA-hBCL-xL_63x_2019_12_20__12_23_13.ome.tif", 898, 718,     45,
    "Cos7_eGFP-hL6-L59A_HA-hBCL-xL_63x_2019_12_20__12_29_05.ome.tif", 718, 862,    -45
  )) |>
  mark_arrows("arrows", at = tibble::tribble(
    ~file,                                                              ~x,  ~y,
    "Cos7_eGFP-hL6-I56A_HA-hBCL-xL_63x_2019_12_20__12_23_13.ome.tif",  808, 754,
    "Cos7_eGFP-hL6-I56A_HA-hBCL-xL_63x_2019_12_20__12_23_13.ome.tif", 1006, 718,
    "Cos7_eGFP-hL6-L59A_HA-hBCL-xL_63x_2019_12_20__12_29_05.ome.tif",  736, 898
  ))

fig
#> <montage_data> 6 images from 2 files, 3 channels
#>   crop "crop": 60 x 60 um
#>   zoom "zoom": 15 x 15 um, rotates with the crop
#>   zoom "zoom 2": 15 x 15 um, rotates with the crop
#>   zoom "tilted": 10 x 25 um
#>   arrows "arrows": 3 arrowheads
```

Positions are the region’s center in pixels of the full image, counted
from 0 as in Fiji, and sizes are in micrometres, so all panels share one
magnification. Every image has every region, at the same size. The data
holds one crop and any number of zooms; each zoom lies within the crop,
and every region within its image. Open the gadget on the data again to
change it.

### Crops and zooms

A figure shows the marks by name.
[`add_crop()`](https://jbengler.github.io/tidymontage/reference/add_crop.md)
shows the crop instead of the full image.
[`add_zoom()`](https://jbengler.github.io/tidymontage/reference/add_zoom.md)
adds a blow-up as a new **view**: panels of their own, which the grid
places next to the main panels. A box marks the region on all main
panels (`box = "merge"` limits it to the merges):

``` r

fig |>
  tidymontage(x = mutant) |>
  add_merge(Cy3, `Alexa Fluor 488`, DAPI) |>
  add_crop() |>
  add_zoom("zoom")
```

![](reference/figures/README-crop-zoom.png)

``` r

fig |>
  tidymontage(x = mutant) |>
  add_merge(Cy3, `Alexa Fluor 488`, DAPI) |>
  add_crop() |>
  add_zoom("zoom") |> 
  preview_positions()
```

![](reference/figures/README-unnamed-chunk-3.png)

``` r

fig |>
  tidymontage(x = mutant) |>
  add_merge(Cy3, `Alexa Fluor 488`, DAPI) |>
  add_crop() |>
  add_zoom("zoom") |> 
  preview_exposure("DAPI")
#> ℹ "DAPI": 'Cos7_eGFP-hL6-I56A_HA-hBCL-xL_63x_2019_12_20__12_23_13.ome.tif' (the brightest of 2
#>   images).
#> ℹ Percentiles from 2 images sharing its display range.
```

![](reference/figures/README-unnamed-chunk-4.png)

Display ranges are computed from the full images, so cropping doesn’t
change brightness. Map `view` yourself to put views elsewhere, and
choose levels as usual:

``` r

fig |>
  tidymontage(x = mutant, y = view, channel = "merge") |>
  add_merge(Cy3, `Alexa Fluor 488`, DAPI) |>
  add_zoom("zoom", width = 20, height = 20)
```

![](reference/figures/README-zoom-rows.png)

Rows and columns can differ in shape: all panels in a row share a height
and all panels in a column a width. So zooms can be flat strips, on rows
of their own below the crops:

``` r

fig |>
  tidymontage(x = channel, y = c(mutant, view)) |>
  add_merge(Cy3, `Alexa Fluor 488`, DAPI) |>
  add_crop() |>
  add_zoom("zoom", height = 4)
```

![](reference/figures/README-zoom-strips.png)

Call
[`add_zoom()`](https://jbengler.github.io/tidymontage/reference/add_zoom.md)
again for more zooms. With two or more, each zoom gets a number in the
order they are added, shown in the top-left corner of its boxes and its
panels:

``` r

fig |>
  tidymontage(x = view, y = mutant, channel = "merge") |>
  add_merge(Cy3, `Alexa Fluor 488`, DAPI) |>
  add_crop() |>
  add_zoom("zoom") |>
  add_zoom("zoom 2")
```

![](reference/figures/README-zoom-numbered.png)

Sizes and angles in the data can be overridden in the figure, for all
images at once, which is handy while trying things out:
`add_crop(width = 40)` keeps each image’s center.

Crops and zooms can be rotated, for structures that run at an angle. The
angle is the one Fiji reports for a line drawn along the structure, in
degrees counterclockwise, and can differ between images; in the gadget,
rotate a region with the handle at the end of its direction line. The
panels show the rotated regions upright. A zoom without an angle rotates
with the crop, so its box sits square in it. Here, the crop is marked
again with angles:

``` r

rotated <- fig |>
  mark_crop("crop", width = 60, at = tibble::tribble(
    ~file,                                                             ~x,  ~y, ~angle,
    "Cos7_eGFP-hL6-I56A_HA-hBCL-xL_63x_2019_12_20__12_23_13.ome.tif", 844, 718,     30,
    "Cos7_eGFP-hL6-L59A_HA-hBCL-xL_63x_2019_12_20__12_29_05.ome.tif", 754, 988,    -20
  ))

rotated |>
  tidymontage(x = view, y = mutant, channel = "merge") |>
  add_merge(Cy3, `Alexa Fluor 488`, DAPI) |>
  add_crop() |>
  add_zoom("zoom")
```

![](reference/figures/README-rotated.png)

A zoom marked with angles has angles of its own, such as `"tilted"`
above. This is decided per image: where a zoom’s angle is `NA`, it
rotates with the crop on that image.

``` r

fig |>
  tidymontage(x = view, y = mutant, channel = "merge") |>
  add_merge(Cy3, `Alexa Fluor 488`, DAPI) |>
  add_crop() |>
  add_zoom("tilted")
```

![](reference/figures/README-rotated-2.png)

### Smoothing zooms

Strongly enlarged zooms show pixel noise.
[`add_blur()`](https://jbengler.github.io/tidymontage/reference/add_blur.md)
smooths the chosen views or channels with a Gaussian filter, like
*Gaussian Blur* in Fiji, and treats every condition alike. Display
ranges still come from the raw images. A blur changes pixel values, so
report it in the methods; it is part of the printed recipe:

``` r

fig |>
  tidymontage(x = view, y = mutant, channel = "merge") |>
  add_merge(Cy3, "Alexa Fluor 488", DAPI) |>
  add_crop() |>
  add_zoom("zoom") |>
  add_blur(sigma = 0.06, view = "zoom")
```

![](reference/figures/README-blur.png)

### Arrowheads

[`add_arrows()`](https://jbengler.github.io/tidymontage/reference/add_arrows.md)
points at locations with arrowheads, marked in the data (the gadget’s
Arrows tool, or
[`mark_arrows()`](https://jbengler.github.io/tidymontage/reference/mark_arrows.md)).
An arrowhead belongs to an image, not to a channel: it is drawn at the
same place in every panel of that image, merges included, and in zooms
wherever its tip is inside. Arrowheads are white on dark panels and
black on light ones:

``` r

fig |>
  tidymontage(x = mutant, channel = c("Cy3", "Alexa Fluor 488", "merge")) |>
  adjust_colors(`Alexa Fluor 488` = "black") |>
  add_merge(Cy3, `Alexa Fluor 488`) |>
  add_arrows("arrows", size = 3)
```

![](reference/figures/README-arrows.png)

### Finding exposure and positions

Two previews help to check settings before fine-tuning them.
[`preview_exposure()`](https://jbengler.github.io/tidymontage/reference/preview_exposure.md)
shows one image of a channel with 25 combinations of display ranges,
ordered by how the image looks: brighter to the right (lower `max`),
darker background downwards (higher `min`). The current setting is
outlined. The percentiles come from all images of the channel, as in the
montage:

``` r

montage_cz <- fig |>
  tidymontage(x = mutant) |>
  add_merge(Cy3, `Alexa Fluor 488`, DAPI) |>
  add_crop() |>
  add_zoom("zoom")

montage_cz |>
  preview_exposure("Cy3")
#> ℹ "Cy3": 'Cos7_eGFP-hL6-L59A_HA-hBCL-xL_63x_2019_12_20__12_29_05.ome.tif' (the brightest of 2
#>   images).
#> ℹ Percentiles from 2 images sharing its display range.
```

![](reference/figures/README-preview-exposure.png)

[`preview_positions()`](https://jbengler.github.io/tidymontage/reference/preview_positions.md)
shows the full images with pixel axes, as the marks in the data use
them, with the montage’s crop and zoom outlined. To move them, open
[`montage_gadget()`](https://jbengler.github.io/tidymontage/reference/montage_gadget.md):

``` r

montage_cz |>
  preview_positions()
```

![](reference/figures/README-preview-positions.png)

### Hero layout

Layouts work like themes: the same montage with `layout = "hero"` shows
one big panel per block, by default the merge of the crop, next to the
single channels of the zoom, labelled outside the images. Nothing else
changes:

``` r

fig |>
  tidymontage(x = mutant, layout = "hero") |>
  add_merge(Cy3, `Alexa Fluor 488`, DAPI) |>
  add_crop() |>
  add_zoom("zoom") |>
  add_scale_bar()
```

![](reference/figures/README-hero.png)

[`layout_hero()`](https://jbengler.github.io/tidymontage/reference/layouts.md)
moves the small panels to the `"bottom"` or `"left"`, `labels = FALSE`
removes their labels, and
[`panel()`](https://jbengler.github.io/tidymontage/reference/panel.md)
chooses other hero or side panels:

``` r

fig |>
  tidymontage(x = mutant, layout = layout_hero(position = "bottom", labels = FALSE)) |>
  add_merge(Cy3, `Alexa Fluor 488`, DAPI) |>
  add_crop() |>
  add_zoom("zoom") |> 
  add_scale_bar() |> 
  adjust_colors(DAPI = "#F1CD36") |> 
  add_color_legend(position = "bottom")
```

![](reference/figures/README-hero-bottom.png)

``` r

fig |>
  tidymontage(x = mutant, layout = layout_hero(position = "bottom", side = panel(channel = c("Cy3", "Alexa Fluor 488", "merge"), view = c("zoom")))) |>
  add_merge(Cy3, `Alexa Fluor 488`, DAPI) |>
  add_crop() |>
  add_zoom("zoom") |> 
  add_scale_bar() |> 
  adjust_colors(DAPI = "#F1CD36")
```

![](reference/figures/README-unnamed-chunk-5.png)

``` r

fig |>
  tidymontage(x = mutant, layout = layout_hero(position = "bottom", side = panel(channel = c("Cy3", "Alexa Fluor 488", "merge"), view = c("zoom")))) |>
  add_merge(Cy3, `Alexa Fluor 488`, DAPI, colors = c(DAPI = "#F1CD36")) |>
  add_crop() |>
  add_zoom("zoom") |> 
  add_scale_bar() |> 
  adjust_colors(DAPI = "#000000", Cy3 = "#000000", `Alexa Fluor 488` = "#000000")
```

![](reference/figures/README-unnamed-chunk-6.png)

``` r

fig |>
  tidymontage(x = mutant, layout = layout_hero(position = "bottom")) |>
  add_merge(Cy3, `Alexa Fluor 488`, DAPI, colors = c(DAPI = "#F1CD36")) |>
  add_crop() |>
  add_zoom("zoom") |> 
  add_scale_bar() |> 
  adjust_colors(DAPI = "#000000", Cy3 = "#000000", `Alexa Fluor 488` = "#000000")
```

![](reference/figures/README-unnamed-chunk-7.png)

``` r

fig |>
  tidymontage(x = mutant) |>
  add_merge(Cy3, `Alexa Fluor 488`, DAPI, colors = c(DAPI = "#F1CD36")) |>
  add_crop() |>
  add_zoom("zoom") |> 
  add_scale_bar() |> 
  adjust_colors(DAPI = "#000000", Cy3 = "#000000", `Alexa Fluor 488` = "#000000")
```

![](reference/figures/README-unnamed-chunk-8.png)

Side panels can have another shape than the hero. With `stack = TRUE`,
they are stacked: below the hero, each strip is as wide as the hero, for
example a flat zoom of each channel under a big merge.
[`adjust_size()`](https://jbengler.github.io/tidymontage/reference/adjust_size.md)
sets one side of each montage here, and the other follows from the
layout:

``` r

fig |>
  tidymontage(x = mutant, layout = layout_hero(position = "right", stack = TRUE)) |>
  add_merge(Cy3, `Alexa Fluor 488`, DAPI) |>
  add_crop() |>
  add_zoom("zoom", width = 4) |> 
  add_scale_bar() |> 
  adjust_size(width = 120) |> 
  adjust_colors(DAPI = "#F1CD36") |> 
  add_color_legend(position = "bottom")
#> Warning in tidymontage::save_montage(x, file, dpi = 200): Label "Alexa Fluor 488" is longer than the side panels.
#> ℹ Use shorter channel names, e.g. with `mutate(channel = ...)`, or label with `add_color_legend()`
#>   instead.
#> Label "Alexa Fluor 488" is longer than the side panels.
#> ℹ Use shorter channel names, e.g. with `mutate(channel = ...)`, or label with `add_color_legend()`
#>   instead.
#> Warning: Label "Alexa Fluor 488" is longer than the side panels.
#> ℹ Use shorter channel names, e.g. with `mutate(channel = ...)`, or label with `add_color_legend()`
#>   instead.
#> Label "Alexa Fluor 488" is longer than the side panels.
#> ℹ Use shorter channel names, e.g. with `mutate(channel = ...)`, or label with `add_color_legend()`
#>   instead.
```

![](reference/figures/README-unnamed-chunk-9.png)

``` r

fig |>
  tidymontage(x = mutant) |>
  add_merge(Cy3, `Alexa Fluor 488`, DAPI) |>
  add_crop() |>
  add_zoom("zoom", width = 4) |> 
  add_scale_bar() |> 
  adjust_size(height = 110) |> 
  adjust_colors(DAPI = "#F1CD36") |> 
  add_color_legend(position = "bottom")
```

![](reference/figures/README-unnamed-chunk-10.png)

``` r

fig |>
  tidymontage(x = mutant, layout = layout_hero(position = "bottom", stack = TRUE)) |>
  add_merge(Cy3, `Alexa Fluor 488`, DAPI) |>
  add_crop() |>
  add_zoom("zoom", height = 3) |> 
  add_scale_bar() |> 
  adjust_size(width = 100) |> 
  adjust_colors(DAPI = "#F1CD36") |> 
  add_color_legend(position = "bottom")
```

![](reference/figures/README-unnamed-chunk-11.png)

### Colour legend

[`add_color_legend()`](https://jbengler.github.io/tidymontage/reference/add_color_legend.md)
explains the colours, like a ggplot2 legend: a swatch and the name of
each channel shown, including the members of merges. In a hero layout,
it can replace the labels of the small panels. It goes at the bottom
(the default), on top or on the right, outside the panels, so the
montage grows and the panels keep their size:

``` r

fig |>
  tidymontage(x = mutant, layout = layout_hero(position = "bottom", labels = FALSE)) |>
  add_merge(Cy3, `Alexa Fluor 488`, DAPI) |>
  add_crop() |>
  add_zoom("zoom") |>
  add_scale_bar() |>
  add_color_legend()
```

![](reference/figures/README-legend.png)

### Show what was stained: renaming channels and views

Channels carry the fluorophore names from the microscope metadata, which
is practical in code. The figure should show what was stained.
[`rename_channels()`](https://jbengler.github.io/tidymontage/reference/rename_channels.md)
changes the names shown in headers, side panel labels and the legend,
and
[`rename_views()`](https://jbengler.github.io/tidymontage/reference/rename_channels.md)
does the same for views. All other steps keep using the original names,
wherever the renames sit in the pipe:

``` r

fig |>
  tidymontage(x = mutant, layout = layout_hero(position = "bottom", labels = FALSE)) |>
  add_merge(Cy3, "Alexa Fluor 488", DAPI) |>
  add_crop() |>
  add_zoom("zoom") |>
  add_scale_bar() |>
  add_color_legend() |>
  rename_channels(Cy3 = "HA-BCL-xL", "Alexa Fluor 488" = "eGFP-L6", DAPI = "DNA")
```

![](reference/figures/README-rename.png)

### Scale bars and headers

[`add_scale_bar()`](https://jbengler.github.io/tidymontage/reference/add_scale_bar.md)
draws one scale bar per view, in its bottom-right panel; all panels of a
view share one magnification, so one bar is enough. Without a length, a
round length of about a fifth of the panel is chosen. Scale bars need a
known pixel size.

Row and column headers name the mapped levels. When several dimensions
share an axis, the headers are nested;
[`adjust_headers()`](https://jbengler.github.io/tidymontage/reference/adjust_headers.md)
hides or restyles them:

``` r

fig |>
  tidymontage(x = mutant) |>
  add_merge(Cy3, `Alexa Fluor 488`, DAPI) |>
  add_crop() |>
  add_zoom("zoom") |>
  add_scale_bar()
```

![](reference/figures/README-annotated.png)

### Recipes and exact sizes

The montage keeps its recipe, and
[`get_panels()`](https://jbengler.github.io/tidymontage/reference/get_panels.md)
shows the layout in mm without reading any pixels:

``` r

cat(format(montage), sep = "\n")
#> <tidymontage> 4 images from 1 file, 4 channels
#> tidymontage(data, width = 140, height = 140)
#> steps:
#>   1. adjust_colors(`Hoechst 33258` = "#56B4E9")
#>   2. adjust_exposure(min = "p0.1", max = "p99.8", .by = channel)
#>   3. add_merge(`Alexa Fluor 647`, `Alexa Fluor 555`, `Alexa Fluor 488`, `Hoechst 33258`, name = "merge")
get_panels(montage)
#> # A tibble: 5 × 16
#>     col   row channel view   xmin  ymin  xmax  ymax merge overlap background px_xmin px_xmax px_ymin
#>   <int> <int> <chr>   <chr> <dbl> <dbl> <dbl> <dbl> <lgl> <lgl>   <chr>        <dbl>   <dbl>   <dbl>
#> 1     1     1 Alexa … full    0    4.69  27.2  31.9 FALSE FALSE   black            1    2024       1
#> 2     2     1 Alexa … full   28.2  4.69  55.4  31.9 FALSE FALSE   black            1    2024       1
#> 3     3     1 Alexa … full   56.4  4.69  83.6  31.9 FALSE FALSE   black            1    2024       1
#> 4     4     1 Hoechs… full   84.6  4.69 112.   31.9 FALSE FALSE   black            1    2024       1
#> 5     5     1 merge   full  113.   4.69 140    31.9 TRUE  FALSE   black            1    2024       1
#> # ℹ 2 more variables: px_ymax <dbl>, angle <dbl>
```

Like plots in tidyplots, montages have a **fixed physical size**: by
default, the panels and gaps (without headers) fit into a box of 90 x 90
mm, keeping the shape of the panels. Set the size in
[`tidymontage()`](https://jbengler.github.io/tidymontage/reference/tidymontage.md)
or later with
[`adjust_size()`](https://jbengler.github.io/tidymontage/reference/adjust_size.md);
giving only one side lets the other follow.
[`tidymontage_options()`](https://jbengler.github.io/tidymontage/reference/tidymontage_options.md)
changes the default for all montages of a session; this README uses
`tidymontage_options(width = 140, height = 140)`. Printing and saving
use the same size, so the figure looks the same on screen and in the
file:

``` r

montage |>
  adjust_size(width = 180) |>
  save_montage("figure.pdf")
#> Saved figure.pdf (180 x 40.2 mm).
```

### The layout explains itself

Every panel must show exactly one image, and the montage says so when it
doesn’t:

``` r

# two mutants, but only channels are mapped
fig |> tidymontage(x = channel) |> get_panels()
#> Error in `get_panels()`:
#> ! 2 images would share one panel (channel = Cy3).
#> ℹ Each panel shows one image. Summarise z-slices or time points first, e.g. `summarise(img =
#>   max(img), .by = ...)`, or map another column such as filepath to `x` or `y`.

# levels can be chosen and ordered
fig |>
  tidymontage(x = mutant, channel = "DAPI") |>
  get_panels()
#> # A tibble: 2 × 17
#>     col   row channel view  mutant  xmin  ymin  xmax  ymax merge overlap background px_xmin px_xmax
#>   <int> <int> <chr>   <chr> <chr>  <dbl> <dbl> <dbl> <dbl> <lgl> <lgl>   <chr>        <dbl>   <dbl>
#> 1     1     1 DAPI    full  I56A     0    4.69  69.5  74.2 FALSE FALSE   black            1    1796
#> 2     2     1 DAPI    full  L59A    70.5  4.69 140    74.2 FALSE FALSE   black            1    1796
#> # ℹ 3 more variables: px_ymin <dbl>, px_ymax <dbl>, angle <dbl>

# unlinking display ranges across channels is possible, but flagged
tidymontage(fig, x = mutant) |> adjust_exposure(.by = mutant)
#> Warning: A display range is shared by several channels.
#> ℹ Display ranges are usually linked per channel: include channel in `.by` of `adjust_exposure()`.
```

![](reference/figures/README-layout-errors.png)
