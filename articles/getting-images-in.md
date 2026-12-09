# Getting your images in

tidymontage reads **TIFF** and **OME-TIFF** files. Microscopes save
their own formats, such as CZI (Zeiss), ND2 (Nikon), LIF (Leica) or OIR
(Olympus). Convert them to OME-TIFF, the format tidymontage reads best:
channel names, colours, pixel size and z-steps are kept in its metadata.

The easiest tool is [Fiji](https://imagej.net/software/fiji/downloads),
which you may have already. It reads microscope files with Bio-Formats,
which comes with Fiji, so there is nothing else to install. Convert a
few files by hand, or a whole folder with a macro.

One rule applies to every method: **the file name must end in
`.ome.tif`**. With only `.tif`, Bio-Formats writes a plain TIFF without
the OME metadata.

## File by file in Fiji

### 1. Open the file

Drag the file onto the Fiji window, or use *File \> Import \>
Bio-Formats*. The *Bio-Formats Import Options* dialog opens:

- **View stack with:** *Hyperstack*
- **Color mode:** *Composite*, which shows the channel colours stored in
  the file
- Leave the *Split channels*, *Split focal planes* and *Split
  timepoints* options **unticked**.

Click *OK*. If the file holds several scenes (positions or wells), Fiji
asks which ones to open. Choose one; you’ll save each scene as a file of
its own.

### 2. Check the calibration (optional)

*Image \> Properties…* shows the pixel size. If it reads *pixel* instead
of *µm*, the file has no calibration, and tidymontage can’t draw scale
bars for it.

### 3. Save as OME-TIFF

Choose *Plugins \> Bio-Formats \> Bio-Formats Exporter* (or type
“Bio-Formats Exporter” into Fiji’s search bar). Give the file a name
that **ends in `.ome.tif`** and click *Save*.

In the options that follow:

- Leave *Write each Z section*, *Write each timepoint* and *Write each
  channel to a separate file* **unticked**, so the image becomes one
  file.
- **Compression:** *LZW* (lossless, smaller files) or *Uncompressed*.
  Avoid the JPEG options, which change pixel values.

Repeat for each file, and for each scene of files with several scenes.

## A whole folder: Fiji macro

The macro
[`convert_to_ome_tiff.ijm`](https://github.com/jbengler/tidymontage/blob/master/inst/fiji/convert_to_ome_tiff.ijm)
does the same for all microscope files in a folder, including its
subfolders:

1.  Download it: open the [raw
    file](https://raw.githubusercontent.com/jbengler/tidymontage/master/inst/fiji/convert_to_ome_tiff.ijm)
    and save it with your browser (*File \> Save Page As…*). If you have
    tidymontage installed, it is also on your computer:
    `system.file("fiji", "convert_to_ome_tiff.ijm", package = "tidymontage")`.
2.  In Fiji, open it with *File \> Open…*. It opens in the script
    editor.
3.  Click *Run*, then choose the folder with your microscope files and
    an empty folder for the OME-TIFF files.

The macro

- writes one `.ome.tif` per file, or one per scene (`name_s1.ome.tif`,
  `name_s2.ome.tif`, …) for files with several scenes;
- keeps the subfolder structure of the input folder;
- skips files that were converted before, so you can run it again after
  adding new files;
- converts CZI, ND2, LIF, OIR, OIB, OIF, VSI, LSM, IMS, LEI, ZVI and DV
  files. For other formats, add their extension to the list at the top
  of the macro.

Slide scanner files (whole slides with resolution pyramids) don’t fit
this approach; use the command line tool below.

## Command line: bfconvert

For pipelines, computing clusters or very large files, Bio-Formats also
has a command line tool,
[bfconvert](https://bio-formats.readthedocs.io/en/stable/users/comlinetools/conversion.html).

## Check the result

Read the converted files and check where their metadata came from.
OME-TIFFs should show `ome-xml` for both the metadata and the pixel
size:

``` r

library(tidymontage)
library(dplyr)

read_images("ome-tiff") |>
  distinct(file = basename(filepath), channel, color, pixel_size, meta_source, pixel_size_source)
```

If `meta_source` says `imagej` or `tiff`, the file was not written as
OME-TIFF; most often its name doesn’t end in `.ome.tif`. If `pixel_size`
is `NA`, scale bars can’t be drawn: check the calibration in the
original file.

## One image per file, with a unique name

Where crops, zooms and arrowheads sit is stored per file, by its name
without the folder, so
[`montage_data()`](https://jbengler.github.io/tidymontage/reference/montage_data.md)
needs every file name to be unique and every file to hold a single image
(one series). The macro already writes one file per scene. If subfolders
contain files of the same name, such as `control/cell_1.ome.tif` and
`mutant/cell_1.ome.tif`, rename them first;
[`montage_data()`](https://jbengler.github.io/tidymontage/reference/montage_data.md)
says which names clash. To read the files of all subfolders:

``` r

images <- read_images(list.files("ome-tiff", "\\.ome\\.tif$", recursive = TRUE, full.names = TRUE))
cell_data <- montage_data(images)
```

Then mark positions with `montage_gadget(cell_data)` and build the
figure with `tidymontage(cell_data)`, as shown in the README.
