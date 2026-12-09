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
#' arrowheads. Only marks of that kind can be selected and changed; the
#' others are dimmed. Where marks lie on top of each other, the one added
#' last is on top.
#'
#' The first image is the **master**: the crop and the zooms are drawn
#' there by dragging open a rectangle, and copied to all images. A zoom is
#' drawn rotated with the crop. Scale the selected region by dragging a
#' corner (hold Shift to keep its aspect ratio): it scales about its centre,
#' so its position stays the same on all images. Its size is shown below it.
#' Backspace deletes it. A zoom's name is set on the left. Regions can't be
#' added, renamed, resized or deleted on the other images, so all images have
#' the same regions of the same size.
#'
#' On every image, including the master, you then move each region by
#' dragging it or with the arrow keys (Shift: 10 pixels), and rotate it with
#' the handle at the end of its direction line (hold Shift to rotate in steps
#' of 15 degrees). Whether a zoom rotates with the crop is set per image, on
#' the left: a zoom that rotates with the crop has no handle of its own;
#' switched off, it keeps the crop's angle as its own, to rotate from there.
#'
#' Arrowheads are placed per image: with the Arrows tool, a click adds one,
#' a click on one selects it, to drag it or move it with the arrow keys;
#' Backspace deletes it. The gadget edits one set of arrowheads; other sets
#' in the data are kept as they are.
#'
#' Images are shown as a composite of all channels in their colours, each
#' with its contrast stretched between the 0.1 and 99.9 percentiles. Go from
#' image to image with the numbered buttons (1 is the master; the file name
#' is shown above the image), or with the keys \eqn{\leftarrow} and
#' \eqn{\rightarrow} while nothing is selected (Esc lets go). A region that
#' reaches beyond its image, or a zoom beyond the crop, turns red, as does
#' the image's number, and blocks "Copy code".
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
# units, at), `at` with file, x, y, angle in pixels (NA: a zoom rotates with
# the crop on that file); and arrow sets as list(name, at).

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

# A new crop or zoom, drawn on the master image: centre x, y and size w, h
# in its pixels, the size along the region's own axes (a zoom is drawn
# rotated with the crop). Sizes as for gadget_resize(). On the other images,
# a crop goes to the same relative position; a zoom keeps its offset from
# the crop's centre, in the crop's frame and in micrometres, so it lands on
# the same part of each crop.
gadget_add_region <- function(regions, files, type, x, y, w, h) {
  units <- gadget_units(files)
  crop <- Filter(function(r) r$type == "crop", regions)
  if (type == "crop" && length(crop) > 0) {
    return(regions)
  }
  if (type == "zoom" && length(crop) > 0) {
    c0 <- crop[[1]]$at
    ang <- ifelse(is.na(c0$angle), 0, c0$angle) * pi / 180
    dx <- x - c0$x[1]
    dy <- y - c0$y[1]
    u <- dx * cos(ang[1]) - dy * sin(ang[1])
    v <- dx * sin(ang[1]) + dy * cos(ang[1])
    f <- if (all(is.finite(files$pixel_size))) files$pixel_size[1] / files$pixel_size else rep(1, nrow(files))
    xs <- c0$x + u * f * cos(ang) + v * f * sin(ang)
    ys <- c0$y - u * f * sin(ang) + v * f * cos(ang)
  } else {
    xs <- x / files$size_x[1] * files$size_x
    ys <- y / files$size_y[1] * files$size_y
  }
  at <- tibble::tibble(
    file = files$file,
    x = pmin(pmax(round(xs), 0), files$size_x - 1),
    y = pmin(pmax(round(ys), 0), files$size_y - 1),
    angle = if (type == "crop") 0 else NA_real_
  )
  r <- list(
    name = if (type == "crop") "crop" else unique_region_name(regions, "zoom"),
    type = type, width = 1, height = 1, units = units, at = at
  )
  regions <- if (type == "crop") c(list(r), regions) else c(regions, list(r))
  gadget_resize(regions, files, r$name, w, h)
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

# Whether zoom r rotates with the crop on a file: it has no angle there.
gadget_follows <- function(r, file) {
  r$type == "zoom" && is.na(r$at$angle[r$at$file == file][1])
}

# The angle of region r on a file: its own, or the crop's for a zoom that
# rotates with it there.
gadget_angle <- function(r, regions, file) {
  if (gadget_follows(r, file)) {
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

# What the browser draws over the image of `file`, in image pixels. `set` is
# the arrow set the gadget edits, `asel` the selected arrowhead (a row of it).
gadget_overlay <- function(files, regions, arrows, file, sel = NULL, set = NULL, asel = NULL,
                           problems = gadget_problems(regions, files)) {
  k <- match(file, files$file)
  regs <- lapply(regions, function(r) {
    px <- region_px(r, files)
    list(
      name = r$name, type = r$type,
      x = r$at$x[r$at$file == file], y = r$at$y[r$at$file == file],
      w = px$w[k], h = px$h[k], angle = gadget_angle(r, regions, file),
      size = paste0(format_num(r$width), " \u00d7 ", format_num(r$height), if (r$units == "um") " \u00b5m" else " px"),
      turn = !gadget_follows(r, file), sel = identical(r$name, sel),
      bad = any(problems$file == file & problems$name == r$name)
    )
  })
  marks <- list()
  for (a in arrows) {
    current <- identical(a$name, set)
    for (j in which(a$at$file == file)) {
      marks[[length(marks) + 1]] <- list(
        row = j, x = a$at$x[j], y = a$at$y[j], current = current, sel = current && identical(as.integer(j), as.integer(asel))
      )
    }
  }
  # sizes are set on the master image only
  list(w = files$size_x[k], h = files$size_y[k], master = k == 1, regions = regs, arrows = marks)
}

# A region moved or rotated on a file: whole pixels inside the image, angles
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
  if (!is.null(angle) && !gadget_follows(r, file)) r$at$angle[j] <- normalize_angle(angle)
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
            "input.tool == 'zoom' && output.has_sel",
            shiny::div(class = "tm-master-only", shiny::textInput("name", "Name", updateOn = "blur")),
            shiny::checkboxInput("follow_crop", "Rotate with the crop", TRUE)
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
.tm-side { width: 260px; padding-right: 16px; height: 100%; display: flex; flex-direction: column; overflow-y: auto; }
.tm-files .shiny-options-group { display: flex; flex-wrap: wrap; gap: 4px; max-height: 230px; overflow-y: auto; }
.tm-files .radio-inline { margin: 0; padding: 0; }
.tm-files .radio-inline input { position: absolute; opacity: 0; pointer-events: none; }
.tm-files .radio-inline input + span > span { display: inline-block; min-width: 32px; padding: 3px 6px; text-align: center;
  border: 1px solid #ccc; border-radius: 4px; background: #fff; cursor: pointer; font-size: 13px; }
.tm-files .radio-inline:hover input + span > span { background: #f0f0f0; }
.tm-files .radio-inline input:checked + span > span { background: #337ab7; border-color: #2e6da4; color: #fff; }
.tm-files .radio-inline input + span > span.tm-bad { color: #D7263D; border-color: #D7263D; font-weight: bold; }
.tm-files .radio-inline input:checked + span > span.tm-bad { background: #D7263D; color: #fff; }
.tm-locked .tm-master-only { opacity: 0.45; pointer-events: none; }
.tm-status { margin-top: auto; padding-top: 10px; color: #666; font-size: 12px; white-space: pre-line; }
#tm_wrap { height: 100%; position: relative; display: flex; flex-direction: column; }
.tm-caption { flex: none; padding: 2px 0 6px; font-size: 13px; color: #333; text-align: center; }
.tm-plot { flex: 1 1 auto; min-height: 0; }
#image_plot img { -webkit-user-drag: none; user-select: none; }
"

# Regions and arrowheads are drawn in the browser, on an SVG over the plot,
# from their geometry in image pixels ("tm_overlay"). The mouse is handled
# there too: it finds what is under it, of the current tool only, and moves,
# rotates or scales it; what is let go is sent to R ("drag_end", "resize_end",
# "arrow_end"). On the master image, dragging where there is nothing draws a
# new crop or zoom ("draw_end"); a zoom is drawn rotated with the crop. A click
# without moving is sent as "click", with what it hit. Of regions on top of
# each other, the last is on top.
#
# The plot is drawn with no margins and asp = 1, so the image is centred in
# the plot and scaled to fit; that gives the mapping from screen to image
# pixels. Angles are counterclockwise in image coordinates (y down): a
# region's x axis is (cos a, -sin a).
gadget_js <- r"---(
(function() {
  var ns = 'http://www.w3.org/2000/svg';
  var colors = { crop: '#FFD23F', zoom: '#3FC1FF', bad: '#FF3B4E', arrow: '#FFFFFF', sel: '#FFD23F' };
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
  function cropOf() { return arr(ov.regions).filter(function(r) { return r.type === 'crop'; })[0]; }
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
  function frame(a, dx, dy) {
    a = rad(a);
    return { u: dx * Math.cos(a) - dy * Math.sin(a), v: dx * Math.sin(a) + dy * Math.cos(a) };
  }
  function inside(r, p) {
    var f = frame(r.angle, p.x - r.x, p.y - r.y);
    return Math.abs(f.u) <= r.w / 2 && Math.abs(f.v) <= r.h / 2;
  }
  // the rotation handle, beyond the middle of the region's right edge
  function handle(r, g) { return at(r, r.w / 2 + 24 / g.s, 0); }
  // the corner handles, which scale the selected region on the master image
  var signs = [[-1, -1], [1, -1], [1, 1], [-1, 1]];
  function corners(r) { return signs.map(function(sg) { return at(r, sg[0] * r.w / 2, sg[1] * r.h / 2); }); }
  function scalable(r) { return r.sel && ov.master && r.type === tool(); }
  // a new region can be drawn on the master: any zoom, a crop if there is none
  function drawable() {
    var t = tool();
    return ov.master && (t === 'zoom' || t === 'crop' && !cropOf());
  }
  // regions as shown: with the one being dragged where the mouse has it;
  // zooms that rotate with the crop rotate with it
  function shown() {
    var regs = arr(ov.regions).map(function(r) { return $.extend({}, r); });
    if (!live || !live.name) return regs;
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
  // what is under the mouse, of the current tool: an arrowhead of the set;
  // or the selected region's handles, then the topmost region (the last)
  function hit(g, p) {
    if (tool() === 'arrows') {
      var s = arrowSize(g), near = 0.6 * s / g.s, found = null;
      arr(ov.arrows).forEach(function(m) {
        var c = arrowMid(m, s, g);
        if (m.current && Math.hypot(p.x - c.x, p.y - c.y) < near) found = { kind: 'arrow', m: m };
      });
      return found;
    }
    var regs = arr(ov.regions).filter(function(r) { return r.type === tool(); });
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
    var top = null;
    regs.forEach(function(r) { if (inside(r, p)) top = r; });
    return top ? { kind: 'move', r: top } : null;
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
    function label(x, y, text, col, op, anchor, angle) {
      var t = el(svg, 'text', { x: 0, y: 0, fill: col, 'font-size': 12, 'font-family': 'sans-serif', 'text-anchor': anchor,
                                'fill-opacity': op, stroke: 'black', 'stroke-width': 3, 'stroke-opacity': 0.6 * op,
                                'paint-order': 'stroke', 'stroke-linejoin': 'round',
                                transform: 'translate(' + x + ',' + y + ') rotate(' + (angle || 0) + ')' });
      t.textContent = text;
    }
    function box(r, col, op, width, dash) {
      var k = corners(r).map(P);
      var pts = k.map(function(q) { return q.join(','); }).join(' ');
      el(svg, 'polygon', { points: pts, fill: 'none', stroke: 'black', 'stroke-width': width + 1.5, 'stroke-opacity': 0.5 * op });
      el(svg, 'polygon', { points: pts, fill: 'none', stroke: col, 'stroke-width': width, 'stroke-opacity': op,
                           'stroke-dasharray': dash || 'none' });
      return k;
    }
    shown().forEach(function(r) {
      var col = r.bad ? colors.bad : colors[r.type];
      // regions of another tool are dimmed
      var off = r.type !== tool(), op = off ? 0.45 : 1, sel = r.sel && !off;
      var k = box(r, col, op, sel ? 2.5 : 1.5);
      var c = P([r.x, r.y]);
      el(svg, 'circle', { cx: c[0], cy: c[1], r: 2.5, fill: col, 'fill-opacity': op });
      if (sel && r.turn) {
        var h = P(handle(r, g));
        el(svg, 'line', { x1: c[0], y1: c[1], x2: h[0], y2: h[1], stroke: col, 'stroke-width': 1.5, 'stroke-dasharray': '5 4' });
        el(svg, 'circle', { cx: h[0], cy: h[1], r: 6, fill: 'white', stroke: col, 'stroke-width': 2 });
      }
      if (scalable(r)) {
        k.forEach(function(q) {
          el(svg, 'rect', { x: q[0] - 4.5, y: q[1] - 4.5, width: 9, height: 9, fill: 'white', stroke: col, 'stroke-width': 2 });
        });
      }
      label(k[0][0], k[0][1] - 5, r.name + (r.bad ? ' \u2715' : ''), col, op, 'start', -r.angle);
      // the size of the selected region, below it
      if (sel) {
        // below the middle of the lowest edge
        var by = k.slice().sort(function(a, b) { return b[1] - a[1]; });
        label((by[0][0] + by[1][0]) / 2, by[0][1] + 16, r.size, col, 1, 'middle');
      }
    });
    // a region being drawn
    if (live && live.draw) box(live, colors[live.type], 1, 2, '6 4');
    // arrowheads: tip at the point, pointing up-left as in the figure
    var dim = tool() !== 'arrows';
    arr(ov.arrows).forEach(function(m) {
      var x = m.x, y = m.y;
      if (live && live.arrow === m.row && m.current) { x = live.x; y = live.y; }
      var c = P([x, y]), s = arrowSize(g), d = s / Math.SQRT2, n = s * 0.3 / Math.SQRT2;
      var pts = [c, [c[0] + d + n, c[1] + d - n], [c[0] + d - n, c[1] + d + n]].map(function(q) { return q.join(','); }).join(' ');
      var sel = m.sel && !dim;
      el(svg, 'polygon', { points: pts, fill: m.current ? colors.arrow : '#AAAAAA',
                           stroke: sel ? colors.sel : 'black', 'stroke-width': sel ? 3 : 1.5, 'stroke-linejoin': 'round',
                           'fill-opacity': dim || !m.current ? 0.6 : 1 });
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
    var keys = ['ArrowLeft', 'ArrowRight', 'ArrowUp', 'ArrowDown', 'Backspace', 'Delete', 'Escape'];
    if (keys.indexOf(e.key) < 0 || e.metaKey || e.ctrlKey || e.altKey) return;
    e.preventDefault();
    e.stopImmediatePropagation();
    Shiny.setInputValue('key', { key: e.key, shift: e.shiftKey, t: Date.now() }, { priority: 'event' });
  }, true);

  $(document).on('mousedown', '#image_plot img', function(e) {
    if (e.button !== 0) return;
    e.preventDefault();
    if (document.activeElement && document.activeElement.blur) document.activeElement.blur();
    var g = geom();
    if (!g) return;
    var p = toImage(g, e), h = hit(g, p);
    press = { x0: e.clientX, y0: e.clientY, moved: false, p: p, h: h, draw: !h && drawable() };
  });
  $(document).on('mousemove', function(e) {
    var g = geom();
    if (!g) return;
    var p = toImage(g, e);
    if (!press) {
      var im = image(), h = hit(g, p);
      if (im) im.style.cursor = !h ? (tool() === 'arrows' || drawable() ? 'crosshair' : 'default') :
        h.kind === 'turn' ? 'grab' : h.kind === 'move' || h.kind === 'arrow' ? 'move' :
        h.kind === 'scale' ? (h.corner % 2 === 0 ? 'nwse-resize' : 'nesw-resize') : 'pointer';
      return;
    }
    if (!press.moved && Math.hypot(e.clientX - press.x0, e.clientY - press.y0) < 4) return;
    press.moved = true;
    var h = press.h, a;
    if (press.draw) {
      // a zoom is drawn in the crop's frame, a crop upright; Shift: a square
      var crop = cropOf();
      a = tool() === 'zoom' && crop ? crop.angle : 0;
      var f = frame(a, p.x - press.p.x, p.y - press.p.y), du = f.u, dv = f.v;
      if (e.shiftKey) { var m = Math.max(Math.abs(du), Math.abs(dv)); du = du < 0 ? -m : m; dv = dv < 0 ? -m : m; }
      var c = at({ x: press.p.x, y: press.p.y, angle: a }, du / 2, dv / 2);
      live = { draw: true, type: tool(), x: c[0], y: c[1], w: Math.abs(du), h: Math.abs(dv), angle: a };
    } else if (!h) {
      return;
    } else if (h.kind === 'arrow') {
      live = { arrow: h.m.row, x: h.m.x + p.x - press.p.x, y: h.m.y + p.y - press.p.y };
    } else if (h.kind === 'move') {
      live = { name: h.r.name, x: h.r.x + p.x - press.p.x, y: h.r.y + p.y - press.p.y, angle: h.r.angle };
    } else if (h.kind === 'scale') {
      // the mouse in the region's frame: the corner follows it, the centre stays
      var r = h.r, q = frame(r.angle, p.x - r.x, p.y - r.y);
      var w = Math.max(2, 2 * Math.abs(q.u)), hh = Math.max(2, 2 * Math.abs(q.v));
      if (e.shiftKey) { var k = Math.max(w / r.w, hh / r.h); w = r.w * k; hh = r.h * k; }
      live = { name: r.name, x: r.x, y: r.y, angle: r.angle, w: w, h: hh };
    } else {
      a = -Math.atan2(p.y - h.r.y, p.x - h.r.x) * 180 / Math.PI;
      if (e.shiftKey) a = Math.round(a / 15) * 15;
      live = { name: h.r.name, x: h.r.x, y: h.r.y, angle: a };
    }
    render();
  });
  $(document).on('mouseup', function(e) {
    if (!press) return;
    var pr = press, g = geom();
    press = null;
    var send = function(name, v) { v.t = Date.now(); Shiny.setInputValue(name, v, { priority: 'event' }); };
    if (pr.moved && live) {
      if (live.draw) {
        // too small to be meant: nothing
        if (g && live.w * g.s >= 6 && live.h * g.s >= 6) {
          send('draw_end', { type: live.type, x: live.x, y: live.y, w: live.w, h: live.h });
          return;
        }
      } else if (live.arrow != null) {
        send('arrow_end', { row: live.arrow, x: live.x, y: live.y });
        return;
      } else if (pr.h.kind === 'scale') {
        send('resize_end', { name: live.name, w: live.w, h: live.h });
        return;
      } else {
        send('drag_end', { name: live.name, x: live.x, y: live.y, angle: live.angle, turn: pr.h.kind === 'turn' });
        return;
      }
    }
    live = null;
    if (pr.moved) { render(); return; }
    var h = pr.h;
    send('click', {
      x: pr.p.x, y: pr.p.y,
      region: h && h.r ? h.r.name : null,
      row: h && h.kind === 'arrow' ? h.m.row : null
    });
  });
})();
)---"

# Server ---------------------------------------------------------------------------------

gadget_server <- function(data, object = "cells") {
  files <- data_files(data$images)
  master <- files$file[1]
  no_arrows <- tibble::tibble(file = character(), x = numeric(), y = numeric())
  function(input, output, session) {
    has_marks <- length(data$regions) > 0 || length(data$arrows) > 0
    state <- shiny::reactiveValues(
      regions = unname(data$regions), arrows = unname(data$arrows),
      # marks from the script were checked before
      visited = if (has_marks) files$file else master,
      sel = if (length(data$regions) > 0) data$regions[[1]]$name,
      # the gadget edits one arrow set: the data's first, or "arrows"; any
      # others are kept as they are
      set = if (length(data$arrows) > 0) data$arrows[[1]]$name else "arrows",
      asel = NULL
    )
    problems <- shiny::reactive(gadget_problems(state$regions, files))
    current <- shiny::reactive(input$file %||% master)
    on_master <- shiny::reactive(identical(current(), master))
    tool <- shiny::reactive(input$tool %||% "crop")
    of_type <- function(type) Filter(function(r) r$type == type, state$regions)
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
        files, state$regions, state$arrows, current(), state$sel, state$set, state$asel, problems()
      ))
    })

    # the images, as numbered buttons: red for problems
    shiny::observeEvent(input$file, {
      state$visited <- union(state$visited, input$file)
      state$asel <- NULL
    })
    shiny::observe({
      shiny::updateRadioButtons(
        session, "file",
        choiceNames = file_labels(files, problems()),
        choiceValues = files$file, selected = shiny::isolate(current()), inline = TRUE
      )
    })

    # the tool: the crop and zoom tools select a region of their kind, the
    # last (on top)
    shiny::observeEvent(input$tool, {
      state$asel <- NULL
      if (!tool() %in% c("crop", "zoom")) return()
      r <- selected()
      if (is.null(r) || r$type != tool()) {
        regs <- of_type(tool())
        state$sel <- if (length(regs) > 0) regs[[length(regs)]]$name
      }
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

    # the zoom's name, set on the master, and whether it rotates with the
    # crop, set on each image
    shiny::observe({
      r <- selected()
      session$sendCustomMessage("tm_lock", list(locked = !on_master()))
      if (is.null(r)) {
        return()
      }
      if (!identical(shiny::isolate(input$name), r$name)) shiny::updateTextInput(session, "name", value = r$name)
      follows <- gadget_follows(r, current())
      if (!identical(shiny::isolate(input$follow_crop), follows)) {
        shiny::updateCheckboxInput(session, "follow_crop", value = follows)
      }
    })
    edit_selected <- function(f) {
      i <- region_index(state$regions, state$sel %||% "")
      if (is.na(i) || !on_master()) {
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
      if (is.null(r) || identical(key, r$name) || !on_master()) return()
      used <- vapply(state$regions, `[[`, character(1), "name")
      if (!nzchar(key) || key %in% used || key == "full") {
        if (nzchar(key) && key %in% c(used, "full")) gadget_notify(paste0("The name \"", key, "\" is taken."))
        shiny::updateTextInput(session, "name", value = r$name)
        return()
      }
      edit_selected(function(r) {
        r$name <- key
        r
      })
      state$sel <- key
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$follow_crop, {
      i <- region_index(state$regions, state$sel %||% "")
      if (is.na(i)) return()
      r <- state$regions[[i]]
      file <- current()
      if (r$type != "zoom" || identical(gadget_follows(r, file), input$follow_crop)) return()
      # switching it off starts from the crop's angle, so nothing jumps
      j <- which(r$at$file == file)
      r$at$angle[j] <- if (input$follow_crop) NA_real_ else gadget_angle(r, state$regions, file)
      regions <- state$regions
      regions[[i]] <- r
      state$regions <- regions
    }, ignoreInit = TRUE)

    delete_selected <- function() {
      i <- region_index(state$regions, state$sel %||% "")
      if (is.na(i) || !on_master() || state$regions[[i]]$type != tool()) return()
      state$regions <- state$regions[-i]
      state$sel <- NULL
    }

    # the mouse: draw, move, rotate and scale regions
    shiny::observeEvent(input$draw_end, {
      d <- input$draw_end
      if (!on_master() || !d$type %in% c("crop", "zoom")) return()
      if (d$type == "crop" && length(of_type("crop")) > 0) return()
      state$regions <- gadget_add_region(state$regions, files, d$type, d$x, d$y, d$w, d$h)
      state$sel <- if (d$type == "crop") "crop" else state$regions[[length(state$regions)]]$name
    })
    shiny::observeEvent(input$drag_end, {
      d <- input$drag_end
      state$sel <- d$name
      state$regions <- gadget_move(state$regions, files, current(), d$name, d$x, d$y, if (isTRUE(d$turn)) d$angle)
    })
    shiny::observeEvent(input$resize_end, {
      d <- input$resize_end
      if (!on_master()) return()
      state$sel <- d$name
      state$regions <- gadget_resize(state$regions, files, d$name, d$w, d$h)
    })

    # arrowheads of the set: add, select, move, delete
    set_index <- function() {
      i <- match(state$set, vapply(state$arrows, `[[`, "", "name"))
      if (is.na(i)) {
        state$arrows <- c(state$arrows, list(list(name = state$set, at = no_arrows)))
        i <- length(state$arrows)
      }
      i
    }
    move_arrow <- function(row, x, y) {
      i <- set_index()
      k <- match(current(), files$file)
      arrows <- state$arrows
      arrows[[i]]$at$x[row] <- min(max(round(x), 0), files$size_x[k] - 1)
      arrows[[i]]$at$y[row] <- min(max(round(y), 0), files$size_y[k] - 1)
      state$arrows <- arrows
    }
    shiny::observeEvent(input$arrow_end, {
      d <- input$arrow_end
      move_arrow(d$row, d$x, d$y)
      state$asel <- d$row
    })
    shiny::observeEvent(input$click, {
      cl <- input$click
      if (tool() == "arrows") {
        if (!is.null(cl$row)) {
          state$asel <- cl$row
          return()
        }
        k <- match(current(), files$file)
        if (cl$x < 0 || cl$y < 0 || cl$x > files$size_x[k] || cl$y > files$size_y[k]) return()
        i <- set_index()
        arrows <- state$arrows
        arrows[[i]]$at <- rbind(arrows[[i]]$at, tibble::tibble(file = current(), x = round(cl$x), y = round(cl$y)))
        state$arrows <- arrows
        state$asel <- nrow(arrows[[i]]$at)
      } else {
        state$sel <- cl$region
      }
    })

    # keys: arrow keys nudge what is selected (Shift: 10 pixels), or go from
    # image to image; Backspace deletes; Esc lets go
    shiny::observeEvent(input$key, {
      key <- input$key$key
      step <- if (isTRUE(input$key$shift)) 10 else 1
      d <- switch(key, ArrowLeft = c(-1, 0), ArrowRight = c(1, 0), ArrowUp = c(0, -1), ArrowDown = c(0, 1), NULL)
      r <- selected()
      if (!is.null(d)) {
        if (tool() == "arrows" && !is.null(state$asel)) {
          a <- state$arrows[[set_index()]]$at
          move_arrow(state$asel, a$x[state$asel] + d[1] * step, a$y[state$asel] + d[2] * step)
        } else if (tool() %in% c("crop", "zoom") && !is.null(r) && r$type == tool()) {
          j <- r$at$file == current()
          state$regions <- gadget_move(state$regions, files, current(), r$name, r$at$x[j] + d[1] * step, r$at$y[j] + d[2] * step)
        } else if (d[1] != 0) {
          k <- match(current(), files$file) + d[1]
          if (k >= 1 && k <= nrow(files)) shiny::updateRadioButtons(session, "file", selected = files$file[k])
        }
      } else if (key %in% c("Backspace", "Delete")) {
        if (tool() == "arrows" && !is.null(state$asel)) {
          i <- set_index()
          arrows <- state$arrows
          arrows[[i]]$at <- arrows[[i]]$at[-state$asel, , drop = FALSE]
          state$arrows <- arrows
          state$asel <- NULL
        } else if (tool() %in% c("crop", "zoom")) {
          delete_selected()
        }
      } else if (key == "Escape") {
        state$sel <- NULL
        state$asel <- NULL
      }
    })

    output$status <- shiny::renderText({
      p <- problems()
      todo <- setdiff(files$file, state$visited)
      hint <- switch(tool(),
        crop = if (length(of_type("crop")) == 0) {
          if (on_master()) "Drag on the image to draw the crop." else "Draw the crop on image 1."
        } else if (on_master()) {
          "Drag to move the crop, a corner to scale it, the handle to rotate it. Arrow keys nudge, Backspace deletes."
        } else {
          "Drag to move the crop, the handle to rotate it. Arrow keys nudge."
        },
        zoom = if (on_master()) {
          "Drag on the image to draw a zoom. Drag a zoom to move it, a corner to scale it, the handle to rotate it (once it doesn't rotate with the crop). Arrow keys nudge, Backspace deletes."
        } else if (length(of_type("zoom")) == 0) {
          "Draw zooms on image 1."
        } else {
          "Drag a zoom to move it, the handle to rotate it (once it doesn't rotate with the crop). Arrow keys nudge."
        },
        arrows = "Click to add an arrowhead, or to select one: drag it or use the arrow keys to move it, Backspace deletes it."
      )
      first <- if (nrow(p) > 0) {
        paste0("Fix first: ", p$name[1], " ", p$problem[1], " on ", p$file[1], ".")
      } else if (length(todo) > 0 && length(state$regions) > 0) {
        paste0(length(todo), " image", if (length(todo) > 1) "s", " not opened yet.")
      }
      paste(c(first, hint), collapse = "\n\n")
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
