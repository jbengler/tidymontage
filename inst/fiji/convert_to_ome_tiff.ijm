// Convert microscope files to OME-TIFF, for tidymontage.
//
// Converts all microscope files in a folder, including its subfolders, into
// OME-TIFF files (.ome.tif) in an output folder, keeping the subfolder
// structure. Files with several scenes (series) become one file per scene,
// named <file>_s1.ome.tif, <file>_s2.ome.tif, ... Files that were converted
// before are skipped, so the macro can be run again after adding files.
//
// How to run: in Fiji, File > Open... this file, then click "Run" in the
// script editor (or Plugins > Macros > Run... and choose this file).
//
// Part of the tidymontage R package: https://github.com/jbengler/tidymontage

// File types to convert. Add others that Bio-Formats reads if you need them.
extensions = newArray(".czi", ".nd2", ".lif", ".oir", ".oib", ".oif", ".vsi", ".lsm", ".ims", ".lei", ".zvi", ".dv");

// Lossless compression; "Uncompressed" also works. Avoid JPEG for figures.
compression = "LZW";

input = getDirectory("Choose the folder with your microscope files");
output = getDirectory("Choose an (empty) folder for the OME-TIFF files");
if (input == output) exit("Please choose different folders for input and output.");

setBatchMode(true);
run("Bio-Formats Macro Extensions");
converted = 0;
skipped = 0;
processFolder(input, output);
setBatchMode(false);
showMessage("OME-TIFF conversion", "Done: " + converted + " file(s) written, " + skipped + " skipped (already converted).");

function processFolder(dir, outDir) {
  list = getFileList(dir);
  for (i = 0; i < list.length; i++) {
    path = dir + list[i];
    if (File.isDirectory(path)) {
      sub = outDir + list[i];
      File.makeDirectory(sub);
      processFolder(path, sub);
    } else if (isMicroscopeFile(list[i])) {
      convertFile(path, outDir);
    }
  }
}

function isMicroscopeFile(name) {
  lower = toLowerCase(name);
  for (k = 0; k < extensions.length; k++) {
    if (endsWith(lower, extensions[k])) return true;
  }
  return false;
}

function convertFile(path, outDir) {
  name = File.getNameWithoutExtension(path);
  Ext.setId(path);
  Ext.getSeriesCount(nSeries);
  Ext.close();
  for (s = 1; s <= nSeries; s++) {
    if (nSeries == 1) {
      out = outDir + name + ".ome.tif";
    } else {
      out = outDir + name + "_s" + s + ".ome.tif";
    }
    if (File.exists(out)) {
      skipped++;
      continue;
    }
    print("Converting " + path + " (scene " + s + " of " + nSeries + ")");
    run("Bio-Formats Importer", "open=[" + path + "] color_mode=Default view=Hyperstack stack_order=XYCZT series_" + s);
    // the file name must end in .ome.tif, or no OME metadata are written
    run("Bio-Formats Exporter", "save=[" + out + "] export compression=" + compression);
    close("*");
    converted++;
  }
}
