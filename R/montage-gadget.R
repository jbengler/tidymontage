#' Mark positions in a gadget
#'
#' Opens the images of the data in a gadget to place the crop, the zooms and
#' arrowheads with the mouse. "Copy code" prints the code that builds the
#' data, `montage_data()` and the `mark_*()` calls ([mark_crop()],
#' [mark_zoom()], [mark_arrows()]), and copies it to the clipboard: paste it
#' over the old assignment in the script. The script stays the record of
#' where everything is; open the gadget on the data again to change it.
#'
#' Choose what to mark with the Tool menu: the crop, the zooms or
#' arrowheads. Only marks of that kind can be selected and moved; the others
#' are dimmed.
#'
#' The first image is the **master**: regions are added, named, sized and
#' deleted there, and copied to all images at the same relative position.
#' Size a region by typing its width and height, or drag a corner of the
#' selected region: it scales about its centre, so its position stays the
#' same on all images (hold Shift to keep its aspect ratio).
#' On every image, including the master, you then move each region by
#' dragging it and turn it with the handle at the end of its direction line
#' (hold Shift to turn in steps of 15 degrees), or type its angle. Regions
#' can't be resized or deleted on the other images, so all images always
#' have the same regions of the same size. A zoom that follows the crop
#' turns with it.
#'
#' Arrowheads are placed per image: with the Arrows tool, a click adds one to
#' the current set, a click on one removes it.
#'
#' Images are shown as a composite of all channels in their colours, each
#' with its contrast stretched between the 0.1 and 99.9 percentiles. Go from
#' image to image with the numbered buttons (1 is the master; the file name
#' is shown above the image) or the keys \eqn{\leftarrow} and
#' \eqn{\rightarrow}. A region that reaches beyond its image, or a zoom
#' beyond the crop, turns red, as does the image's number, and blocks "Copy
#' code".
#'
#' @param x Data from [montage_data()], with or without marks.
#' @param viewer Where to show the gadget, see [shiny::runGadget()].
#'
#' @returns The code, invisibly (it is printed already), as a character
#'   vector that prints as code; empty after Cancel.
#' @examples
#' \dontrun{
#' images <- read_images("cells")
#'
#' # the script, the first time: data without marks
#' cells <- montage_data(images)
#'
#' # "Copy code" prints `cells <- ...`: paste it over the line above, run
#' # it, and edit it again here whenever needed
#' # montage_gadget(cells)
#'
#' tidymontage(cells) |>
#'   add_crop()
#' }
#' @export
montage_gadget <- function(x,
                           viewer = shiny::dialogViewer("tidymontage: mark positions", width = 1300, height = 850)) {
  if (is_tidymontage(x)) {
    cli::cli_abort(c(
      "{.fn montage_gadget} opens the data, not a figure.",
      "i" = "Open it on the data the figure was made from: {.code montage_gadget(cells)}."
    ))
  }
  if (!is_montage_data(x)) {
    cli::cli_abort("{.fn montage_gadget} needs data from {.fn montage_data}, not {.obj_type_friendly {x}}.")
  }
  if (!rlang::is_interactive()) {
    cli::cli_abort("{.fn montage_gadget} opens a gadget and needs an interactive session.")
  }
  rlang::check_installed(c("shiny", "miniUI"), reason = "to mark positions.")
  # the variable the gadget is opened on: the name the code assigns to
  object <- if (is.symbol(substitute(x))) as.character(substitute(x)) else "cells"
  # The gadget prints (and copies) the code itself before it stops: output
  # printed while the gadget closes can get lost in RStudio.
  code <- shiny::runGadget(gadget_ui(x), gadget_server(x, object), viewer = viewer, stopOnCancel = FALSE)
  invisible(code %||% new_data_code(NULL))
}

# Copy code: print the code of the gadget's marks, copy it, and say where it
# goes. Images not opened in the gadget get a warning.
gadget_done <- function(data, regions, arrows, object = "cells", unvisited = character()) {
  code <- new_data_code(mark_calls(regions, arrows), data$inputs, object)
  print(code)
  copy <- requireNamespace("clipr", quietly = TRUE) && clipr::clipr_available()
  if (copy) clipr::write_clip(unclass(code))
  note <- if (copy) {
    cli::format_inline("{cli::col_green(cli::symbol$tick)} Copied the code for {.code {object}} to the clipboard: paste it over the old assignment.")
  } else {
    cli::format_inline("{cli::col_cyan(cli::symbol$info)} Copy the code for {.code {object}} above into the script, over the old assignment (install {.pkg clipr} to have it copied).")
  }
  cat(note, "\n", sep = "")
  if (length(attr(code, "undefined")) > 0) {
    cat(cli::format_inline("{cli::col_yellow('!')} {.fn montage_data} was given code for {.arg images}, which the gadget can't write back: define {.code images <- ...} above."), "\n", sep = "")
  }
  if (length(unvisited) > 0 && length(regions) > 0) {
    cat(cli::format_inline("{cli::col_yellow('!')} Not opened in the gadget, so placed where the first image has them: {.file {unvisited}}."), "\n", sep = "")
  }
  code
}

# Regions ------------------------------------------------------------------------------
#
# The gadget keeps regions as the data does: list(name, type, width, height,
# units, follow_crop, at), `at` with file, x, y, angle in pixels; and arrow
# sets as list(name, at).

# Units for new regions: micrometres if every image has a pixel size.
gadget_units <- function(files) {
  if (all(!is.na(files$pixel_size))) "um" else "px"
}

# The size of a region in pixels on each file.
region_px <- function(r, files) {
  f <- if (r$units == "um") files$pixel_size else rep(1, nrow(files))
  list(w = r$width / f, h = r$height / f)
}

# A region resized on the master image, from its width and height in the
# master's pixels: whole pixels, or micrometres with one decimal; at least
# two pixels.
gadget_resize <- function(regions, files, name, w, h) {
  i <- region_index(regions, name)
  if (is.na(i)) {
    return(regions)
  }
  r <- regions[[i]]
  f <- if (r$units == "um") files$pixel_size[1] else 1
  size <- function(px) {
    px <- max(2, px)
    if (r$units == "um") max(round(px * f, 1), 0.1) else round(px)
  }
  r$width <- size(w)
  r$height <- size(h)
  regions[[i]] <- r
  regions
}

# A new crop or zoom, on all images at the same relative position: the
# centre of the image, or of the crop for a zoom. The crop gets 80 % of the
# master image's shorter side, a zoom a quarter of the crop; both in whole
# micrometres (or pixels) where they are that large.
gadget_new_region <- function(regions, type, files) {
  units <- gadget_units(files)
  scale <- if (units == "um") files$pixel_size[1] else 1
  short <- min(files$size_x[1], files$size_y[1]) * scale
  nice <- function(x) if (x >= 2) floor(x) else signif(x, 2)
  crop <- Filter(function(r) r$type == "crop", regions)
  if (type == "crop") {
    side <- nice(0.8 * short)
    at <- tibble::tibble(file = files$file, x = round(files$size_x / 2), y = round(files$size_y / 2), angle = 0)
    name <- "crop"
  } else {
    base <- if (length(crop) > 0) {
      px <- region_px(crop[[1]], files)
      min(px$w[1], px$h[1]) * scale
    } else {
      0.8 * short
    }
    side <- nice(base / 4)
    at <- zoom_spot(regions, files, side / scale)
    name <- unique_region_name(regions, "zoom")
  }
  r <- list(
    name = name, type = type, width = side, height = side, units = units,
    follow_crop = type == "zoom", at = at
  )
  if (type == "crop") c(list(r), regions) else c(regions, list(r))
}

# Where a new zoom of `side` master pixels goes: the free spot nearest the
# centre of the crop (or the image) on the master image, on a grid in the
# crop's frame, so it doesn't cover other zooms. The same offset from the
# crop's centre, in micrometres, places it on every image; the centre if
# nothing is free.
zoom_spot <- function(regions, files, side) {
  crop <- Filter(function(r) r$type == "crop", regions)
  if (length(crop) > 0) {
    c0 <- crop[[1]]$at
    cx <- c0$x
    cy <- c0$y
    ang <- ifelse(is.na(c0$angle), 0, c0$angle) * pi / 180
    px <- region_px(crop[[1]], files)
    W <- px$w[1]
    H <- px$h[1]
  } else {
    cx <- round(files$size_x / 2)
    cy <- round(files$size_y / 2)
    ang <- rep(0, nrow(files))
    W <- files$size_x[1]
    H <- files$size_y[1]
  }
  # other zooms on the master, in the frame: centres and half sizes
  zooms <- Filter(function(r) r$type == "zoom", regions)
  taken <- lapply(zooms, function(z) {
    j <- match(files$file[1], z$at$file)
    dx <- z$at$x[j] - cx[1]
    dy <- z$at$y[j] - cy[1]
    zp <- region_px(z, files)
    c(u = dx * cos(ang[1]) - dy * sin(ang[1]), v = dx * sin(ang[1]) + dy * cos(ang[1]),
      hw = zp$w[1] / 2, hh = zp$h[1] / 2)
  })
  free <- function(u, v) {
    all(vapply(taken, function(t) {
      abs(u - t[["u"]]) >= side / 2 + t[["hw"]] || abs(v - t[["v"]]) >= side / 2 + t[["hh"]]
    }, logical(1)))
  }
  step <- side * 1.1
  nu <- max(0, floor((W - side) / 2 / step))
  nv <- max(0, floor((H - side) / 2 / step))
  grid <- expand.grid(u = seq(-nu, nu) * step, v = seq(-nv, nv) * step)
  grid <- grid[order(sqrt(grid$u^2 + grid$v^2), grid$v, grid$u), , drop = FALSE]
  spot <- c(0, 0)
  for (k in seq_len(nrow(grid))) {
    if (free(grid$u[k], grid$v[k])) {
      spot <- c(grid$u[k], grid$v[k])
      break
    }
  }
  # the offset on each image, scaled by its pixel size
  f <- if (all(is.finite(files$pixel_size))) files$pixel_size[1] / files$pixel_size else rep(1, nrow(files))
  u <- spot[1] * f
  v <- spot[2] * f
  tibble::tibble(
    file = files$file,
    x = pmin(pmax(round(cx + u * cos(ang) + v * sin(ang)), 0), files$size_x - 1),
    y = pmin(pmax(round(cy - u * sin(ang) + v * cos(ang)), 0), files$size_y - 1),
    angle = NA_real_
  )
}

unique_region_name <- function(regions, base) {
  used <- vapply(regions, `[[`, character(1), "name")
  if (!base %in% used) {
    return(base)
  }
  k <- 2
  while (paste(base, k) %in% used) k <- k + 1
  paste(base, k)
}

region_index <- function(regions, name) {
  match(name, vapply(regions, `[[`, character(1), "name"))
}

# The angle of region r on a file: its own, or the crop's for a zoom that
# follows it.
gadget_angle <- function(r, regions, file) {
  if (isTRUE(r$follow_crop)) {
    crop <- Filter(function(x) x$type == "crop", regions)
    if (length(crop) == 0) {
      return(0)
    }
    r <- crop[[1]]
  }
  a <- r$at$angle[r$at$file == file]
  if (length(a) == 0 || is.na(a)) 0 else a
}

# Problems of the regions, per file: a region beyond its image, or a zoom
# beyond the crop. A data frame of file, name and problem.
gadget_problems <- function(regions, files) {
  out <- list()
  crop <- Filter(function(r) r$type == "crop", regions)
  crop_view <- if (length(crop) > 0) region_view(crop[[1]])
  for (r in regions) {
    view <- region_view(r, parent = if (r$type == "zoom") crop_view)
    for (k in seq_len(nrow(files))) {
      row <- data.frame(filepath = files$filepath[k])
      problem <- tryCatch(
        {
          reg <- view_region(view, row, files$node[[k]], NULL)
          # a crop beyond the image is its own problem, not the zoom's
          crop_reg <- if (r$type == "zoom" && !is.null(crop_view)) {
            tryCatch(view_region(crop_view, row, files$node[[k]], NULL), error = function(e) NULL)
          }
          if (!is.null(crop_reg) && !region_within(reg, crop_reg)) "reaches beyond the crop" else NA_character_
        },
        error = function(e) "reaches beyond the image"
      )
      if (!is.na(problem)) out[[length(out) + 1]] <- data.frame(file = files$file[k], name = r$name, problem = problem)
    }
  }
  if (length(out) == 0) data.frame(file = character(), name = character(), problem = character()) else do.call(rbind, out)
}

# What the browser draws over the image of `file`, in image pixels.
gadget_overlay <- function(files, regions, arrows, file, sel = NULL, set = NULL, problems = gadget_problems(regions, files)) {
  k <- match(file, files$file)
  regs <- lapply(regions, function(r) {
    px <- region_px(r, files)
    list(
      name = r$name, type = r$type,
      x = r$at$x[r$at$file == file], y = r$at$y[r$at$file == file],
      w = px$w[k], h = px$h[k], angle = gadget_angle(r, regions, file),
      turn = !isTRUE(r$follow_crop), sel = identical(r$name, sel),
      bad = any(problems$file == file & problems$name == r$name)
    )
  })
  marks <- list()
  for (a in arrows) {
    at <- a$at[a$at$file == file, , drop = FALSE]
    for (j in seq_len(nrow(at))) {
      marks[[length(marks) + 1]] <- list(set = a$name, j = j, x = at$x[j], y = at$y[j], current = identical(a$name, set))
    }
  }
  # sizes are set on the master image only
  list(w = files$size_x[k], h = files$size_y[k], master = k == 1, regions = regs, arrows = marks)
}

# A region moved or turned on a file: whole pixels inside the image, angles
# with one decimal in (-180, 180].
gadget_move <- function(regions, files, file, name, x, y, angle = NULL) {
  i <- region_index(regions, name)
  if (is.na(i)) {
    return(regions)
  }
  k <- match(file, files$file)
  r <- regions[[i]]
  j <- which(r$at$file == file)
  r$at$x[j] <- min(max(round(x), 0), files$size_x[k])
  r$at$y[j] <- min(max(round(y), 0), files$size_y[k])
  if (!is.null(angle) && !isTRUE(r$follow_crop)) r$at$angle[j] <- normalize_angle(angle)
  regions[[i]] <- r
  regions
}

normalize_angle <- function(a) {
  a <- round(a, 1) %% 360
  if (a > 180) a - 360 else a
}

# Display -------------------------------------------------------------------------------

# Default colours for channels without one.
gadget_palette <- c("#00FF00", "#FF00FF", "#00FFFF", "#FF0000", "#0000FF", "#FFFF00")

# The images of a file as a composite of all channels in their colours, each
# stretched between its 0.1 and 99.9 percentiles, thinned out to at most
# max_px along each side.
gadget_raster <- function(images, file, max_px = 1200) {
  rows <- images[basename(images$filepath) == file, , drop = FALSE]
  # one image per channel: the first (planes are usually projected already)
  rows <- rows[!duplicated(as.character(rows$channel)), , drop = FALSE]
  pixels <- img_pixels(rows$img)
  colors <- if ("color" %in% names(rows)) rows$color else rep(NA_character_, nrow(rows))
  missing <- is.na(colors)
  colors[missing] <- rep_len(gadget_palette, nrow(rows))[missing]
  values <- lapply(pixels, function(m) {
    step <- max(1, ceiling(max(dim(m)) / max_px))
    if (step > 1) m <- m[seq(1, nrow(m), by = step), seq(1, ncol(m), by = step), drop = FALSE]
    r <- stats::quantile(sample_pixels(m), c(0.001, 0.999), names = FALSE)
    scale_intensity(m, r[1], max(r[2], r[1] + 1))
  })
  pack_raster(compose_panel(values, colors))
}

gadget_plot <- function(raster, w, h) {
  op <- graphics::par(mar = c(0, 0, 0, 0), bg = "#222222")
  on.exit(graphics::par(op))
  graphics::plot.new()
  graphics::plot.window(c(0, w), c(h, 0), xaxs = "i", yaxs = "i", asp = 1)
  graphics::rasterImage(raster, 0, h, w, 0, interpolate = FALSE)
}

# Labels of the files: their number (1 is the master), red for problems,
# the file name on hover.
file_labels <- function(files, problems) {
  lapply(seq_len(nrow(files)), function(k) {
    f <- files$file[k]
    shiny::span(class = if (f %in% problems$file) "tm-bad", title = f, k)
  })
}

# UI -------------------------------------------------------------------------------------

gadget_ui <- function(data) {
  files <- data_files(data$images)
  miniUI::miniPage(
    shiny::tags$style(shiny::HTML(gadget_css)),
    shiny::tags$script(shiny::HTML(gadget_js)),
    miniUI::gadgetTitleBar(
      "Mark positions: crop, zooms and arrowheads",
      right = miniUI::miniTitleBarButton("done", "Copy code", primary = TRUE)
    ),
    miniUI::miniContentPanel(
      shiny::fillRow(
        flex = c(NA, 1),
        shiny::div(
          class = "tm-side",
          shiny::div(class = "tm-files", shiny::radioButtons(
            "file", "Images", choiceNames = file_labels(files, gadget_problems(list(), files)),
            choiceValues = files$file, selected = files$file[1], inline = TRUE
          )),
          shiny::selectInput("tool", "Tool", c("Crop" = "crop", "Zoom" = "zoom", "Arrows" = "arrows"), selectize = FALSE),
          shiny::conditionalPanel(
            "input.tool == 'crop'",
            shiny::div(
              class = "tm-master-only tm-buttons",
              shiny::actionButton("add_crop", "Add crop", class = "btn-sm"),
              shiny::actionButton("delete_crop", "Delete", class = "btn-sm")
            )
          ),
          shiny::conditionalPanel(
            "input.tool == 'zoom'",
            shiny::div(class = "tm-regions", shiny::uiOutput("regions")),
            shiny::div(
              class = "tm-master-only tm-buttons",
              shiny::actionButton("add_zoom", "Add zoom", class = "btn-sm"),
              shiny::actionButton("delete_zoom", "Delete", class = "btn-sm")
            )
          ),
          shiny::conditionalPanel(
            "input.tool != 'arrows' && output.has_sel",
            shiny::div(
              class = "tm-edit",
              shiny::div(class = "tm-master-only", shiny::textInput("name", "Name", updateOn = "blur")),
              shiny::div(
                class = "tm-size tm-master-only",
                shiny::numericInput("width", "Width", NA, min = 0, updateOn = "blur"),
                shiny::numericInput("height", "Height", NA, min = 0, updateOn = "blur"),
                shiny::div(class = "tm-units", shiny::textOutput("units", inline = TRUE))
              ),
              shiny::conditionalPanel(
                "input.tool == 'zoom'",
                shiny::div(class = "tm-master-only", shiny::checkboxInput("follow_crop", "Turn with the crop", TRUE))
              ),
              shiny::numericInput("angle", "Angle on this image (\u00b0)", NA, step = 1, updateOn = "blur")
            )
          ),
          shiny::conditionalPanel(
            "input.tool == 'arrows'",
            shiny::selectInput("arrow_set", "Set", character()),
            shiny::div(
              class = "tm-newset",
              shiny::textInput("new_set", NULL, placeholder = "new set"),
              shiny::actionButton("add_set", "Add", class = "btn-sm")
            ),
            shiny::actionButton("clear_arrows", "Remove the set's arrows on this image", class = "btn-sm")
          ),
          shiny::div(class = "tm-status", shiny::textOutput("status"))
        ),
        shiny::div(
          id = "tm_wrap",
          shiny::div(class = "tm-caption", shiny::textOutput("caption", inline = TRUE)),
          shiny::div(class = "tm-plot", shiny::plotOutput("image_plot", height = "100%"))
        )
      )
    )
  )
}

gadget_css <- "
.tm-side { width: 260px; padding-right: 16px; overflow-y: auto; height: 100%; }
.tm-files .shiny-options-group { display: flex; flex-wrap: wrap; gap: 4px; max-height: 230px; overflow-y: auto; }
.tm-files .radio-inline { margin: 0; padding: 0; }
.tm-files .radio-inline input { position: absolute; opacity: 0; pointer-events: none; }
.tm-files .radio-inline input + span > span { display: inline-block; min-width: 32px; padding: 3px 6px; text-align: center;
  border: 1px solid #ccc; border-radius: 4px; background: #fff; cursor: pointer; font-size: 13px; }
.tm-files .radio-inline:hover input + span > span { background: #f0f0f0; }
.tm-files .radio-inline input:checked + span > span { background: #337ab7; border-color: #2e6da4; color: #fff; }
.tm-files .radio-inline input + span > span.tm-bad { color: #D7263D; border-color: #D7263D; font-weight: bold; }
.tm-files .radio-inline input:checked + span > span.tm-bad { background: #D7263D; color: #fff; }
.tm-master { color: #777; font-size: 11px; margin-left: 6px; }
.tm-buttons { margin-bottom: 10px; }
.tm-size { display: flex; gap: 6px; align-items: flex-end; }
.tm-size .form-group { width: 80px; margin-bottom: 6px; }
.tm-units { padding-bottom: 12px; color: #555; }
.tm-newset { display: flex; gap: 6px; }
.tm-newset .form-group { flex: 1; margin-bottom: 6px; }
.tm-locked .tm-master-only { opacity: 0.45; pointer-events: none; }
.tm-status { color: #666; font-size: 12px; margin-top: 10px; }
#tm_wrap { height: 100%; position: relative; display: flex; flex-direction: column; }
.tm-caption { flex: none; padding: 2px 0 6px; font-size: 13px; color: #333; text-align: center; }
.tm-plot { flex: 1 1 auto; min-height: 0; }
#image_plot img { -webkit-user-drag: none; user-select: none; }
"

# Regions and arrowheads are drawn in the browser, on an SVG over the plot,
# from their geometry in image pixels ("tm_overlay"). Dragging happens in the
# browser too: it finds what is under the mouse, moves or turns it with the
# mouse, and sends where it is let go ("drag_end"); a click without moving is
# sent as "click", with what it hit. On the master image, the corners of the
# selected region scale it about its centre ("resize_end"); Shift keeps its
# aspect ratio.
#
# The plot is drawn with no margins and asp = 1, so the image is centred in
# the plot and scaled to fit; that gives the mapping from screen to image
# pixels. Angles are counterclockwise in image coordinates (y down): a
# region's x axis is (cos a, -sin a).
gadget_js <- r"---(
(function() {
  var ns = 'http://www.w3.org/2000/svg';
  var colors = { crop: '#FFD23F', zoom: '#3FC1FF', bad: '#FF3B4E', arrow: '#FFFFFF' };
  var ov = null, press = null, live = null;

  function arr(v) { return v == null ? [] : [].concat(v); }
  function image() { return document.querySelector('#image_plot img'); }
  function geom() {
    var im = image(), wrap = document.getElementById('tm_wrap');
    if (!ov || !im || !wrap) return null;
    var r = im.getBoundingClientRect(), wr = wrap.getBoundingClientRect();
    if (!r.width || !r.height) return null;
    var s = Math.min(r.width / ov.w, r.height / ov.h);
    return { r: r, s: s, left: r.left - wr.left, top: r.top - wr.top,
             ox: (r.width - ov.w * s) / 2, oy: (r.height - ov.h * s) / 2 };
  }
  function toImage(g, e) {
    return { x: (e.clientX - g.r.left - g.ox) / g.s, y: (e.clientY - g.r.top - g.oy) / g.s };
  }
  function el(svg, name, attrs) {
    var e = document.createElementNS(ns, name);
    for (var k in attrs) e.setAttribute(k, attrs[k]);
    svg.appendChild(e);
    return e;
  }
  function tool() { return $('#tool').val(); }
  // arrowheads: about 4 % of the shown image's width, at least 20 px
  function arrowSize(g) { return Math.max(20, 0.04 * ov.w * g.s); }
  // the middle of an arrowhead, which points up-left from its tip
  function arrowMid(m, s, g) { var d = 0.55 * s / Math.SQRT2 / g.s; return { x: m.x + d, y: m.y + d }; }
  function rad(a) { return a * Math.PI / 180; }
  // a point (u, v) in a region's frame, in image pixels
  function at(r, u, v) {
    var a = rad(r.angle);
    return [r.x + u * Math.cos(a) + v * Math.sin(a), r.y - u * Math.sin(a) + v * Math.cos(a)];
  }
  function inside(r, p) {
    var a = rad(r.angle), dx = p.x - r.x, dy = p.y - r.y;
    var u = dx * Math.cos(a) - dy * Math.sin(a), v = dx * Math.sin(a) + dy * Math.cos(a);
    return Math.abs(u) <= r.w / 2 && Math.abs(v) <= r.h / 2;
  }
  // the turning handle, beyond the middle of the region's right edge
  function handle(r, g) { return at(r, r.w / 2 + 24 / g.s, 0); }
  // the corner handles, which scale the selected region on the master image
  var signs = [[-1, -1], [1, -1], [1, 1], [-1, 1]];
  function corners(r) { return signs.map(function(sg) { return at(r, sg[0] * r.w / 2, sg[1] * r.h / 2); }); }
  function scalable(r) { return r.sel && ov.master && r.type === tool(); }
  // regions as shown: with the one being dragged where the mouse has it;
  // zooms that turn with the crop turn with it
  function shown() {
    var regs = arr(ov.regions).map(function(r) { return $.extend({}, r); });
    if (!live) return regs;
    var crop = null;
    regs.forEach(function(r) {
      if (r.name !== live.name) return;
      r.x = live.x; r.y = live.y; r.angle = live.angle;
      if (live.w) { r.w = live.w; r.h = live.h; }
      if (r.type === 'crop') crop = r;
    });
    if (crop) regs.forEach(function(r) { if (r.type === 'zoom' && !r.turn) r.angle = crop.angle; });
    return regs;
  }
  // what is under the mouse: of the tool's regions, the selected one's
  // handles, then the smallest that holds the point; or an arrowhead
  function hit(g, p) {
    var regs = arr(ov.regions);
    if (tool() === 'arrows') {
      var s = arrowSize(g), near = 0.6 * s / g.s, found = null;
      arr(ov.arrows).forEach(function(m) {
        var c = arrowMid(m, s, g);
        if (m.current && Math.hypot(p.x - c.x, p.y - c.y) < near) found = { kind: 'arrow', set: m.set, j: m.j };
      });
      return found;
    }
    regs = regs.filter(function(r) { return r.type === tool(); });
    for (var i = 0; i < regs.length; i++) {
      var r = regs[i];
      if (r.sel && r.turn) {
        var h = handle(r, g);
        if (Math.hypot(p.x - h[0], p.y - h[1]) < 9 / g.s) return { kind: 'turn', r: r };
      }
      if (scalable(r)) {
        var ks = corners(r);
        for (var c = 0; c < 4; c++) {
          if (Math.hypot(p.x - ks[c][0], p.y - ks[c][1]) < 8 / g.s) return { kind: 'scale', r: r, corner: c };
        }
      }
    }
    var best = null;
    regs.forEach(function(r) {
      if (inside(r, p) && (!best || r.w * r.h < best.w * best.h)) best = r;
    });
    return best ? { kind: 'move', r: best } : null;
  }

  function render() {
    var wrap = document.getElementById('tm_wrap');
    if (!wrap) return;
    var svg = wrap.querySelector('svg.tm-overlay');
    if (!svg) {
      svg = document.createElementNS(ns, 'svg');
      svg.setAttribute('class', 'tm-overlay');
      wrap.appendChild(svg);
    }
    while (svg.firstChild) svg.removeChild(svg.firstChild);
    var g = geom();
    if (!g) return;
    svg.style.cssText = 'position:absolute;pointer-events:none;overflow:visible;z-index:25;left:' + g.left +
      'px;top:' + g.top + 'px;width:' + g.r.width + 'px;height:' + g.r.height + 'px;';
    function P(q) { return [g.ox + q[0] * g.s, g.oy + q[1] * g.s]; }
    var dim = tool() === 'arrows';
    shown().forEach(function(r) {
      var col = r.bad ? colors.bad : colors[r.type];
      var k = [at(r, -r.w / 2, -r.h / 2), at(r, r.w / 2, -r.h / 2), at(r, r.w / 2, r.h / 2), at(r, -r.w / 2, r.h / 2)].map(P);
      var pts = k.map(function(q) { return q.join(','); }).join(' ');
      // regions of another tool are dimmed
      var off = r.type !== tool(), op = off ? 0.45 : 1;
      el(svg, 'polygon', { points: pts, fill: 'none', stroke: 'black', 'stroke-width': r.sel ? 4 : 3, 'stroke-opacity': 0.5 * op });
      el(svg, 'polygon', { points: pts, fill: 'none', stroke: col,
                           'stroke-width': r.sel ? 2.5 : 1.5, 'stroke-opacity': op });
      var c = P([r.x, r.y]);
      el(svg, 'circle', { cx: c[0], cy: c[1], r: 2.5, fill: col, 'fill-opacity': op });
      if (r.sel && r.turn && !off) {
        var h = P(handle(r, g)), e = P(at(r, r.w / 2, 0));
        el(svg, 'line', { x1: c[0], y1: c[1], x2: h[0], y2: h[1], stroke: col, 'stroke-width': 1.5, 'stroke-dasharray': '5 4' });
        el(svg, 'circle', { cx: h[0], cy: h[1], r: 6, fill: 'white', stroke: col, 'stroke-width': 2 });
      }
      if (scalable(r)) {
        k.forEach(function(q) {
          el(svg, 'rect', { x: q[0] - 4.5, y: q[1] - 4.5, width: 9, height: 9, fill: 'white', stroke: col, 'stroke-width': 2 });
        });
      }
      var ang = -r.angle;
      var txt = el(svg, 'text', { x: 0, y: -5, fill: col, 'font-size': 12, 'font-family': 'sans-serif',
                                  'fill-opacity': op, stroke: 'black', 'stroke-width': 3, 'stroke-opacity': 0.6 * op,
                                  'paint-order': 'stroke', 'stroke-linejoin': 'round',
                                  transform: 'translate(' + k[0][0] + ',' + k[0][1] + ') rotate(' + ang + ')' });
      txt.textContent = r.name + (r.bad ? ' \u2715' : '');
    });
    // arrowheads: tip at the point, pointing up-left as in the figure
    arr(ov.arrows).forEach(function(m) {
      var c = P([m.x, m.y]), s = arrowSize(g), d = s / Math.SQRT2, n = s * 0.3 / Math.SQRT2;
      var pts = [c, [c[0] + d + n, c[1] + d - n], [c[0] + d - n, c[1] + d + n]].map(function(q) { return q.join(','); }).join(' ');
      el(svg, 'polygon', { points: pts, fill: m.current ? colors.arrow : '#AAAAAA', stroke: 'black', 'stroke-width': 1.5,
                           'stroke-linejoin': 'round',
                           'fill-opacity': m.current || !dim ? 1 : 0.6 });
    });
  }

  $(document).on('shiny:connected', function() {
    Shiny.addCustomMessageHandler('tm_overlay', function(m) {
      ov = m;
      if (!press) live = null;
      render();
    });
    Shiny.addCustomMessageHandler('tm_lock', function(m) {
      $('.tm-side').toggleClass('tm-locked', !!m.locked);
      $('#angle').prop('disabled', !m.angle);
    });
  });
  $(document).on('shiny:value', function(e) { if (e.name === 'image_plot') setTimeout(render, 0); });
  $(document).on('change', '#tool', render);
  $(window).on('resize', render);

  // Caught before miniUI, which would take Esc as Cancel and lose the work.
  document.addEventListener('keydown', function(e) {
    var t = e.target, tag = (t.tagName || '').toLowerCase();
    if (tag === 'input' && t.type !== 'radio' && t.type !== 'checkbox' || tag === 'textarea' || tag === 'select') {
      if (e.key === 'Enter') { e.preventDefault(); t.blur(); }
      if (e.key === 'Escape') { e.preventDefault(); e.stopImmediatePropagation(); t.blur(); }
      return;
    }
    var keys = ['ArrowLeft', 'ArrowRight', 'Backspace', 'Delete', 'Escape'];
    if (keys.indexOf(e.key) < 0 || e.metaKey || e.ctrlKey || e.altKey) return;
    e.preventDefault();
    e.stopImmediatePropagation();
    Shiny.setInputValue('key', { key: e.key, t: Date.now() }, { priority: 'event' });
  }, true);

  $(document).on('mousedown', '#image_plot img', function(e) {
    if (e.button !== 0) return;
    e.preventDefault();
    if (document.activeElement && document.activeElement.blur) document.activeElement.blur();
    var g = geom();
    if (!g) return;
    var p = toImage(g, e), h = hit(g, p);
    press = { x0: e.clientX, y0: e.clientY, moved: false, p: p, h: h };
  });
  $(document).on('mousemove', function(e) {
    var g = geom();
    if (!g) return;
    var p = toImage(g, e);
    if (!press) {
      var im = image(), h = hit(g, p);
      if (im) im.style.cursor = !h ? (tool() === 'arrows' ? 'crosshair' : 'default') :
        h.kind === 'turn' ? 'grab' : h.kind === 'move' ? 'move' :
        h.kind === 'scale' ? (h.corner % 2 === 0 ? 'nwse-resize' : 'nesw-resize') : 'pointer';
      return;
    }
    if (!press.moved && Math.hypot(e.clientX - press.x0, e.clientY - press.y0) < 4) return;
    press.moved = true;
    var h = press.h;
    if (!h || h.kind === 'arrow') return;
    var r = h.r;
    if (h.kind === 'move') {
      live = { name: r.name, x: r.x + p.x - press.p.x, y: r.y + p.y - press.p.y, angle: r.angle };
    } else if (h.kind === 'scale') {
      // the mouse in the region's frame: the corner follows it, the centre stays
      var a = rad(r.angle), dx = p.x - r.x, dy = p.y - r.y;
      var u = Math.abs(dx * Math.cos(a) - dy * Math.sin(a)), v = Math.abs(dx * Math.sin(a) + dy * Math.cos(a));
      var w = Math.max(2, 2 * u), hh = Math.max(2, 2 * v);
      if (e.shiftKey) { var f = Math.max(w / r.w, hh / r.h); w = r.w * f; hh = r.h * f; }
      live = { name: r.name, x: r.x, y: r.y, angle: r.angle, w: w, h: hh };
    } else {
      var a = -Math.atan2(p.y - r.y, p.x - r.x) * 180 / Math.PI;
      if (e.shiftKey) a = Math.round(a / 15) * 15;
      live = { name: r.name, x: r.x, y: r.y, angle: a };
    }
    render();
  });
  $(document).on('mouseup', function(e) {
    if (!press) return;
    var pr = press;
    press = null;
    if (pr.moved && live && pr.h.kind === 'scale') {
      Shiny.setInputValue('resize_end', { name: live.name, w: live.w, h: live.h, t: Date.now() }, { priority: 'event' });
      return;
    }
    if (pr.moved && live) {
      Shiny.setInputValue('drag_end', { name: live.name, x: live.x, y: live.y, angle: live.angle,
                                        turn: pr.h.kind === 'turn', t: Date.now() }, { priority: 'event' });
      return;
    }
    live = null;
    if (pr.moved) { render(); return; }
    var h = pr.h;
    Shiny.setInputValue('click', {
      x: pr.p.x, y: pr.p.y,
      region: h && h.r ? h.r.name : null,
      set: h && h.kind === 'arrow' ? h.set : null, j: h && h.kind === 'arrow' ? h.j : null,
      t: Date.now()
    }, { priority: 'event' });
  });
})();
)---"

# Server ---------------------------------------------------------------------------------

gadget_server <- function(data, object = "cells") {
  files <- data_files(data$images)
  master <- files$file[1]
  function(input, output, session) {
    has_marks <- length(data$regions) > 0 || length(data$arrows) > 0
    state <- shiny::reactiveValues(
      regions = unname(data$regions), arrows = unname(data$arrows),
      # marks from the script were checked before
      visited = if (has_marks) files$file else master,
      sel = if (length(data$regions) > 0) data$regions[[1]]$name,
      set = if (length(data$arrows) > 0) data$arrows[[1]]$name
    )
    problems <- shiny::reactive(gadget_problems(state$regions, files))
    current <- shiny::reactive(input$file %||% master)
    rasters <- new.env(parent = emptyenv())
    raster <- shiny::reactive({
      f <- current()
      rasters[[f]] <- rasters[[f]] %||% gadget_raster(data$images, f)
      rasters[[f]]
    })

    output$caption <- shiny::renderText({
      f <- current()
      k <- match(f, files$file)
      paste0(f, if (k == 1) " (master)", "  \u2013  ", k, " of ", nrow(files))
    })
    output$image_plot <- shiny::renderPlot({
      k <- match(current(), files$file)
      gadget_plot(raster(), files$size_x[k], files$size_y[k])
    })
    shiny::observe({
      session$sendCustomMessage("tm_overlay", gadget_overlay(
        files, state$regions, state$arrows, current(), state$sel, state$set, problems()
      ))
    })

    # the images, as numbered buttons: red for problems
    shiny::observeEvent(input$file, {
      state$visited <- union(state$visited, input$file)
    })
    shiny::observe({
      shiny::updateRadioButtons(
        session, "file",
        choiceNames = file_labels(files, problems()),
        choiceValues = files$file, selected = shiny::isolate(current()), inline = TRUE
      )
    })

    # the tool: crop, zoom or arrows; the crop and zoom tools select a region
    # of their kind
    tool <- shiny::reactive(input$tool %||% "crop")
    of_type <- function(type) Filter(function(r) r$type == type, state$regions)
    shiny::observeEvent(input$tool, {
      if (!tool() %in% c("crop", "zoom")) return()
      r <- selected()
      if (is.null(r) || r$type != tool()) {
        regs <- of_type(tool())
        state$sel <- if (length(regs) > 0) regs[[1]]$name
      }
    })

    # the zoom list and the fields of the selected region
    output$regions <- shiny::renderUI({
      names <- vapply(of_type("zoom"), `[[`, character(1), "name")
      if (length(names) == 0) {
        return(shiny::div(class = "tm-status", "No zooms yet."))
      }
      shiny::radioButtons(
        "region", "Zooms",
        choices = names, selected = shiny::isolate(state$sel) %||% character()
      )
    })
    shiny::observe({
      sel <- state$sel
      if (!identical(shiny::isolate(input$region), sel)) {
        shiny::updateRadioButtons(session, "region", selected = sel %||% character())
      }
    })
    shiny::observeEvent(input$region, {
      if (!identical(input$region, state$sel)) state$sel <- input$region
    })
    selected <- shiny::reactive({
      i <- region_index(state$regions, state$sel %||% "")
      if (is.na(i)) NULL else state$regions[[i]]
    })
    output$has_sel <- shiny::reactive({
      r <- selected()
      !is.null(r) && r$type == tool()
    })
    shiny::outputOptions(output, "has_sel", suspendWhenHidden = FALSE)
    shiny::observe({
      r <- selected()
      on_master <- identical(current(), master)
      session$sendCustomMessage("tm_lock", list(
        locked = !on_master,
        angle = !is.null(r) && !isTRUE(r$follow_crop)
      ))
      if (is.null(r)) {
        shiny::updateTextInput(session, "name", value = "")
        shiny::updateNumericInput(session, "width", value = NA)
        shiny::updateNumericInput(session, "height", value = NA)
        shiny::updateNumericInput(session, "angle", value = NA)
        return()
      }
      if (!identical(shiny::isolate(input$name), r$name)) shiny::updateTextInput(session, "name", value = r$name)
      if (!identical(shiny::isolate(input$width), r$width)) shiny::updateNumericInput(session, "width", value = r$width)
      if (!identical(shiny::isolate(input$height), r$height)) shiny::updateNumericInput(session, "height", value = r$height)
      if (!identical(shiny::isolate(input$follow_crop), r$follow_crop)) {
        shiny::updateCheckboxInput(session, "follow_crop", value = r$follow_crop)
      }
      a <- gadget_angle(r, state$regions, current())
      if (!isTRUE(all.equal(shiny::isolate(input$angle), a))) shiny::updateNumericInput(session, "angle", value = a)
    })
    output$units <- shiny::renderText({
      r <- selected()
      if (is.null(r)) "" else if (r$units == "um") "\u00b5m" else "px"
    })

    # editing on the master: name, size, following the crop
    edit_selected <- function(f) {
      i <- region_index(state$regions, state$sel %||% "")
      if (is.na(i) || !identical(current(), master)) {
        return(invisible())
      }
      regions <- state$regions
      r <- f(regions[[i]])
      if (is.null(r)) {
        return(invisible())
      }
      regions[[i]] <- r
      state$regions <- regions
    }
    shiny::observeEvent(input$name, {
      key <- trimws(input$name)
      r <- selected()
      if (is.null(r) || identical(key, r$name)) return()
      used <- vapply(state$regions, `[[`, character(1), "name")
      if (!nzchar(key) || key %in% used || key == "full") {
        if (nzchar(key) && key %in% c(used, "full")) gadget_notify(paste0("The name \"", key, "\" is taken."))
        return()
      }
      edit_selected(function(r) {
        r$name <- key
        r
      })
      state$sel <- key
    }, ignoreInit = TRUE)
    for (side in c("width", "height")) {
      local({
        s <- side
        shiny::observeEvent(input[[s]], {
          v <- input[[s]]
          if (!is.numeric(v) || is.na(v) || v <= 0) return()
          edit_selected(function(r) {
            if (isTRUE(all.equal(r[[s]], v))) return(NULL)
            r[[s]] <- v
            r
          })
        }, ignoreInit = TRUE)
      })
    }
    shiny::observeEvent(input$follow_crop, {
      edit_selected(function(r) {
        if (r$type != "zoom" || identical(r$follow_crop, input$follow_crop)) return(NULL)
        r$follow_crop <- input$follow_crop
        # switching it off starts from the crop's angle on each image
        r$at$angle <- if (r$follow_crop) NA_real_ else
          vapply(r$at$file, function(f) gadget_angle(list(follow_crop = TRUE), state$regions, f), numeric(1), USE.NAMES = FALSE)
        r
      })
    }, ignoreInit = TRUE)
    # the angle on the image shown
    shiny::observeEvent(input$angle, {
      r <- selected()
      a <- input$angle
      if (is.null(r) || isTRUE(r$follow_crop) || !is.numeric(a) || is.na(a)) return()
      if (isTRUE(all.equal(gadget_angle(r, state$regions, current()), a))) return()
      j <- r$at$file == current()
      state$regions <- gadget_move(state$regions, files, current(), r$name, r$at$x[j], r$at$y[j], a)
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$add_crop, {
      if (!identical(current(), master)) return()
      if (any(vapply(state$regions, `[[`, "", "type") == "crop")) {
        gadget_notify("The data has a crop already; a montage has one.")
        return()
      }
      state$regions <- gadget_new_region(state$regions, "crop", files)
      state$sel <- "crop"
    })
    shiny::observeEvent(input$add_zoom, {
      if (!identical(current(), master)) return()
      state$regions <- gadget_new_region(state$regions, "zoom", files)
      state$sel <- state$regions[[length(state$regions)]]$name
    })
    delete_selected <- function() {
      i <- region_index(state$regions, state$sel %||% "")
      if (is.na(i) || !identical(current(), master) || state$regions[[i]]$type != tool()) return()
      type <- state$regions[[i]]$type
      state$regions <- state$regions[-i]
      regs <- of_type(type)
      state$sel <- if (length(regs) > 0) regs[[1]]$name
    }
    shiny::observeEvent(input$delete_crop, delete_selected())
    shiny::observeEvent(input$delete_zoom, delete_selected())

    # the mouse: drag to move or turn, click to select or place arrowheads
    shiny::observeEvent(input$drag_end, {
      d <- input$drag_end
      state$sel <- d$name
      state$regions <- gadget_move(state$regions, files, current(), d$name, d$x, d$y, if (isTRUE(d$turn)) d$angle)
    })
    shiny::observeEvent(input$resize_end, {
      d <- input$resize_end
      if (!identical(current(), master)) {
        return()
      }
      state$sel <- d$name
      state$regions <- gadget_resize(state$regions, files, d$name, d$w, d$h)
    })
    shiny::observeEvent(input$click, {
      cl <- input$click
      if (tool() == "arrows") {
        arrows <- state$arrows
        if (!is.null(cl$set)) {
          i <- match(cl$set, vapply(arrows, `[[`, "", "name"))
          at <- arrows[[i]]$at
          rows <- which(at$file == current())
          arrows[[i]]$at <- at[-rows[cl$j], , drop = FALSE]
        } else {
          k <- match(current(), files$file)
          if (cl$x < 0 || cl$y < 0 || cl$x > files$size_x[k] || cl$y > files$size_y[k]) return()
          if (length(arrows) == 0) {
            arrows <- list(list(name = "arrows", at = tibble::tibble(file = character(), x = numeric(), y = numeric())))
            state$set <- "arrows"
          }
          i <- match(state$set %||% arrows[[1]]$name, vapply(arrows, `[[`, "", "name"))
          arrows[[i]]$at <- rbind(arrows[[i]]$at, tibble::tibble(file = current(), x = round(cl$x), y = round(cl$y)))
        }
        state$arrows <- arrows
      } else {
        state$sel <- cl$region %||% state$sel
      }
    })

    # arrow sets
    shiny::observe({
      sets <- vapply(state$arrows, `[[`, character(1), "name")
      shiny::updateSelectInput(session, "arrow_set", choices = sets, selected = state$set %||% character())
    })
    shiny::observeEvent(input$arrow_set, {
      if (nzchar(input$arrow_set)) state$set <- input$arrow_set
    })
    shiny::observeEvent(input$add_set, {
      key <- trimws(input$new_set)
      sets <- vapply(state$arrows, `[[`, character(1), "name")
      if (!nzchar(key) || key %in% sets) {
        if (key %in% sets) gadget_notify(paste0("A set is already called \"", key, "\"."))
        return()
      }
      state$arrows <- c(state$arrows, list(list(name = key, at = tibble::tibble(file = character(), x = numeric(), y = numeric()))))
      state$set <- key
      shiny::updateTextInput(session, "new_set", value = "")
    })
    shiny::observeEvent(input$clear_arrows, {
      i <- match(state$set %||% "", vapply(state$arrows, `[[`, "", "name"))
      if (is.na(i)) return()
      arrows <- state$arrows
      arrows[[i]]$at <- arrows[[i]]$at[arrows[[i]]$at$file != current(), , drop = FALSE]
      state$arrows <- arrows
    })

    # keys: images back and forth, delete the selected region (master)
    shiny::observeEvent(input$key, {
      k <- match(current(), files$file)
      key <- input$key$key
      if (key %in% c("ArrowLeft", "ArrowRight")) {
        k <- k + if (key == "ArrowRight") 1 else -1
        if (k >= 1 && k <= nrow(files)) shiny::updateRadioButtons(session, "file", selected = files$file[k])
      } else if (key %in% c("Backspace", "Delete") && tool() %in% c("crop", "zoom")) {
        delete_selected()
      } else if (key == "Escape") {
        state$sel <- NULL
      }
    })

    output$status <- shiny::renderText({
      p <- problems()
      todo <- setdiff(files$file, state$visited)
      if (nrow(p) > 0) {
        paste0("Fix first: ", p$name[1], " ", p$problem[1], " on ", p$file[1], ".")
      } else if (tool() == "crop" && length(of_type("crop")) == 0) {
        "Add a crop on the master image."
      } else if (tool() == "zoom" && length(of_type("zoom")) == 0) {
        "Add zooms on the master image."
      } else if (length(todo) > 0 && length(state$regions) > 0) {
        paste0(length(todo), " image", if (length(todo) > 1) "s", " not opened yet.")
      } else if (tool() == "arrows") {
        "Click to add an arrowhead, click one to remove it."
      } else if (identical(current(), master)) {
        "Drag to move, the handle to turn (Shift: 15\u00b0 steps), a corner to scale (Shift: keep shape)."
      } else {
        "Drag to move, drag the handle to turn (Shift: 15\u00b0 steps)."
      }
    })

    shiny::observeEvent(input$done, {
      p <- problems()
      if (nrow(p) > 0) {
        gadget_notify(paste0("Fix first: ", p$name[1], " ", p$problem[1], " on ", p$file[1], "."), type = "error")
        return()
      }
      regions <- state$regions
      arrows <- Filter(function(a) nrow(a$at) > 0, state$arrows)
      arrows <- lapply(arrows, function(a) {
        a$at <- a$at[order(match(a$at$file, files$file)), , drop = FALSE]
        a
      })
      unvisited <- setdiff(files$file, state$visited)
      shiny::stopApp(gadget_done(data, regions, arrows, object, unvisited))
    })
    shiny::observeEvent(input$cancel, {
      code <- new_data_code(NULL)
      print(code)
      shiny::stopApp(code)
    })
  }
}

gadget_notify <- function(msg, type = "warning") {
  if (requireNamespace("shiny", quietly = TRUE) && !is.null(shiny::getDefaultReactiveDomain())) {
    try(shiny::showNotification(msg, type = type), silent = TRUE)
  }
  invisible()
}
