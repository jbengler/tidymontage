#' Mark the crop and zooms on the images
#'
#' Records in the data where the crop and the zooms are on each image.
#' [tidymontage()] makes a figure from the data, and [add_crop()] and
#' [add_zoom()] show them there by name. `mark_*()` calls are printed by
#' [montage_gadget()], as part of the code that builds the data; they can
#' also be typed.
#'
#' A region has one size for all images, so all panels share the same
#' magnification; its position and angle are given per image, in `at`. The
#' data holds at most one crop and any number of zooms. Every zoom must lie
#' within the crop of each image, and every region within its image.
#'
#' Positions are the region's **center** in pixels of the full image, counted
#' from 0 at the left and top edge as in ImageJ / Fiji: the position Fiji
#' shows for the mouse pointer on an uncalibrated image. Angles are in
#' degrees, counterclockwise, as Fiji measures the angle of a line drawn
#' along a structure (*Analyze > Measure*): the region's width runs along
#' that line, and its panel shows it upright.
#'
#' Marking a region again with the same name replaces it.
#'
#' @param data Data from [montage_data()].
#' @param name Name of the region. It is the name of the view in the layout,
#'   such as `view = "crop"`, and must be unique in the data.
#' @param width,height Size of the region. In micrometres by default, which
#'   keeps the magnification equal even if images have different pixel sizes.
#' @param at Positions: a data frame with one row per image and the columns
#'   `file` (the file name, without folder), `x` and `y` (the center in
#'   pixels) and, optionally, `angle` (degrees, counterclockwise; `0` if
#'   missing).
#' @param units Units of `width` and `height`: `"um"` (micrometres, needs a
#'   known pixel size) or `"px"` (pixels).
#' @param follow_crop For zooms: if `TRUE` (the default), the zoom takes the
#'   angle of the crop on each image, so its box sits square in a rotated crop,
#'   and `at` has no angles. If `FALSE`, the zoom has angles of its own,
#'   in the same image coordinates as the crop's.
#'
#' @returns The data with the region marked.
#' @examples
#' \dontrun{
#' cells <-
#'   montage_data(images) |>
#'   mark_crop("crop", width = 40, at = tibble::tribble(
#'     ~file,           ~x,  ~y, ~angle,
#'     "ctrl.ome.tif", 512, 480,     12,
#'     "ko.ome.tif",   430, 505,     -5
#'   )) |>
#'   mark_zoom("zoom", width = 8, at = tibble::tribble(
#'     ~file,           ~x,  ~y,
#'     "ctrl.ome.tif", 530, 470,
#'     "ko.ome.tif",   441, 520
#'   ))
#' }
#' @export
mark_crop <- function(data, name, width, height = width, at, units = c("um", "px")) {
  check_montage_data(data)
  mark_region(data, "crop", name, width, height, at, rlang::arg_match(units), follow_crop = FALSE)
}

#' @rdname mark_crop
#' @export
mark_zoom <- function(data, name, width, height = width, at, units = c("um", "px"),
                      follow_crop = TRUE) {
  check_montage_data(data)
  if (!rlang::is_bool(follow_crop)) {
    cli::cli_abort("{.arg follow_crop} must be {.code TRUE} or {.code FALSE}.")
  }
  mark_region(data, "zoom", name, width, height, at, rlang::arg_match(units), follow_crop = follow_crop)
}

mark_region <- function(data, type, name, width, height, at, units, follow_crop,
                        call = rlang::caller_env()) {
  check_mark_name(name, call)
  for (arg in c("width", "height")) {
    v <- get(arg)
    if (!is.numeric(v) || length(v) != 1 || is.na(v) || v <= 0) {
      cli::cli_abort("{.arg {arg}} must be a single positive number.", call = call)
    }
  }
  old <- data$regions[[name]]
  if (!is.null(old) && old$type != type) {
    cli::cli_abort("The name {.val {name}} is already used by the {old$type}.", call = call)
  }
  if (type == "crop") {
    crop <- data_crop(data)
    if (!is.null(crop) && crop$name != name) {
      cli::cli_abort(c(
        "The data has a crop already: {.val {crop$name}}.",
        "i" = "A montage has one crop; mark further regions with {.fn mark_zoom}."
      ), call = call)
    }
  }
  if (missing(at)) {
    cli::cli_abort("{.arg at} is missing: where is the {type} on each image?", call = call)
  }
  at <- check_at(at, data, call, angle = TRUE, all = TRUE)
  if (type == "zoom" && follow_crop && "angle" %in% names(at) && any(!is.na(at$angle))) {
    cli::cli_abort(c(
      "A zoom that follows the crop takes the crop's angle, so {.arg at} can't have angles.",
      "i" = "Use {.code follow_crop = FALSE} to give the zoom angles of its own."
    ), call = call)
  }
  if (!"angle" %in% names(at)) at$angle <- if (type == "zoom" && follow_crop) NA_real_ else 0
  at$angle[is.na(at$angle) & !(type == "zoom" && follow_crop)] <- 0
  data$regions[[name]] <- list(
    name = name, type = type, width = width, height = height, units = units,
    follow_crop = type == "zoom" && follow_crop, at = at
  )
  # the crop comes first
  types <- vapply(data$regions, `[[`, character(1), "type")
  data$regions <- c(data$regions[types == "crop"], data$regions[types == "zoom"])
  check_data_regions(data, call)
  data
}

#' Mark arrowheads on the images
#'
#' Records in the data where arrowheads point to, such as vesicles or contact
#' sites. [add_arrows()] shows them in a figure by name. Like the other
#' `mark_*()` calls, `mark_arrows()` calls are printed by [montage_gadget()]
#' and can also be typed. Marking a set again with the same name replaces
#' it.
#'
#' @param data Data from [montage_data()].
#' @param name Name of the set of arrowheads, used by [add_arrows()].
#' @param at Positions of the arrow tips: a data frame with the columns
#'   `file` (the file name, without folder), `x` and `y` (in pixels of the
#'   full image, counted from 0 as in ImageJ / Fiji). Any number of rows per
#'   image; images without a row get no arrowheads.
#'
#' @returns The data with the arrowheads marked.
#' @examples
#' \dontrun{
#' cells <-
#'   montage_data(images) |>
#'   mark_arrows("vesicles", at = tibble::tribble(
#'     ~file,           ~x,  ~y,
#'     "ctrl.ome.tif", 498, 431,
#'     "ctrl.ome.tif", 552, 402,
#'     "ko.ome.tif",   418, 520
#'   ))
#' }
#' @export
mark_arrows <- function(data, name, at) {
  check_montage_data(data)
  check_mark_name(name)
  if (missing(at)) {
    cli::cli_abort("{.arg at} is missing: where do the arrowheads point to?")
  }
  at <- check_at(at, data, rlang::current_env(), angle = FALSE, all = FALSE)
  data$arrows[[name]] <- list(name = name, at = at[c("file", "x", "y")])
  data
}

check_mark_name <- function(name, call = rlang::caller_env()) {
  if (!rlang::is_string(name) || is.na(name) || !nzchar(name)) {
    cli::cli_abort("{.arg name} must be a single non-empty string.", call = call)
  }
  if (name == "full") {
    cli::cli_abort("{.val full} is reserved for the view of the full image; choose another name.", call = call)
  }
}

# The crop of the data, or NULL.
data_crop <- function(data) {
  Filter(function(r) r$type == "crop", data$regions)[1][[1]]
}

# Positions: a data frame with file, x, y and, with `angle = TRUE`, an
# optional angle column. Regions (`all = TRUE`) need one row for every file;
# arrows can have any number. Returned with file, x, y (and angle), sorted
# by the files' order.
check_at <- function(at, data, call, angle = FALSE, all = TRUE) {
  if (!is.data.frame(at)) {
    cli::cli_abort(c(
      "{.arg at} must be a data frame with columns {.field file}, {.field x} and {.field y}, not {.obj_type_friendly {at}}.",
      "i" = "Positions are given per image, in pixels."
    ), call = call)
  }
  need <- c("file", "x", "y")
  missing <- setdiff(need, names(at))
  if (length(missing) > 0) {
    cli::cli_abort(c(
      "{.arg at} must have the columns {.field file}, {.field x} and {.field y}.",
      "x" = "Missing: {.field {missing}}."
    ), call = call)
  }
  extra <- setdiff(names(at), c(need, if (angle) "angle"))
  if (length(extra) > 0) {
    cli::cli_abort("{.arg at} can't have the column{?s} {.field {extra}}.", call = call)
  }
  if (!is.character(at$file)) {
    cli::cli_abort("The {.field file} column of {.arg at} must hold file names (strings).", call = call)
  }
  for (k in intersect(c("x", "y", "angle"), names(at))) {
    if (!is.numeric(at[[k]])) {
      cli::cli_abort("The {.field {k}} column of {.arg at} must be numeric.", call = call)
    }
  }
  if (anyNA(at$file) || anyNA(at$x) || anyNA(at$y)) {
    cli::cli_abort("{.arg at} can't have missing files or positions.", call = call)
  }
  files <- data_files(data$images)
  unknown <- setdiff(at$file, files$file)
  if (length(unknown) > 0) {
    cli::cli_abort(c(
      "{.arg at} names file{?s} that {?is/are} not in the data: {.file {unknown}}.",
      "i" = "Use file names without folders, e.g. {.file {files$file[1]}}."
    ), call = call)
  }
  if (all) {
    dup <- unique(at$file[duplicated(at$file)])
    if (length(dup) > 0) {
      cli::cli_abort("{.arg at} has more than one position for {.file {dup}}.", call = call)
    }
    absent <- setdiff(files$file, at$file)
    if (length(absent) > 0) {
      cli::cli_abort(c(
        "{.arg at} needs a position for every image.",
        "x" = "Missing: {.file {absent}}."
      ), call = call)
    }
  }
  f <- files[match(at$file, files$file), ]
  outside <- at$x < 0 | at$x > f$size_x | at$y < 0 | at$y > f$size_y
  if (any(outside)) {
    cli::cli_abort(c(
      "Positions must lie within the image, in pixels from 0 to its width or height.",
      "x" = "Outside: {.file {unique(at$file[outside])}}."
    ), call = call)
  }
  out <- tibble::tibble(file = at$file, x = as.numeric(at$x), y = as.numeric(at$y))
  if ("angle" %in% names(at)) out$angle <- as.numeric(at$angle)
  out[order(match(out$file, files$file)), , drop = FALSE]
}

# Regions lie within their images, zooms within the crop.
check_data_regions <- function(data, call = rlang::caller_env()) {
  files <- data_files(data$images)
  crop <- data_crop(data)
  crop_view <- if (!is.null(crop)) region_view(crop)
  for (r in data$regions) {
    view <- region_view(r, parent = if (r$type == "zoom") crop_view)
    outside <- character()
    for (k in seq_len(nrow(files))) {
      row <- data.frame(filepath = files$filepath[k])
      reg <- view_region(view, row, files$node[[k]], call)
      if (r$type == "zoom" && !is.null(crop_view)) {
        if (!region_within(reg, view_region(crop_view, row, files$node[[k]], call))) {
          outside <- c(outside, files$file[k])
        }
      }
    }
    if (length(outside) > 0) {
      cli::cli_abort(c(
        "The zoom {.val {r$name}} reaches beyond the crop {.val {crop$name}}.",
        "x" = "Affected: {.file {outside}}.",
        "i" = "Move it, make it smaller, or make the crop larger."
      ), call = call)
    }
  }
  invisible(data)
}

# A region of the data as a view for the build: its size and positions, and
# overrides of size and angle from add_crop() or add_zoom(). A zoom that
# follows the crop takes the angle of `parent`.
region_view <- function(r, parent = NULL, width = NULL, height = NULL, units = NULL, angle = NULL) {
  size <- override_size(r, width, height, units)
  list(
    name = r$name, type = r$type, width = size$width, height = size$height, units = size$units,
    center = r$at, angle = angle, follow_crop = isTRUE(r$follow_crop), parent = parent
  )
}

# Size overrides: each side given replaces the data's.
override_size <- function(r, width = NULL, height = NULL, units = NULL) {
  list(width = width %||% r$width, height = height %||% r$height, units = units %||% r$units)
}

# Data code ----------------------------------------------------------------------------
#
# The data as code: montage_data() and mark_*() calls, as printed by
# montage_gadget(). Kept in step with the verbs' signatures by round-trip
# tests.

# The mark_*() calls (as lines of text) that rebuild the given regions and
# arrow sets.
mark_calls <- function(regions, arrows) {
  calls <- list()
  for (r in regions) {
    at <- r$at
    if (r$type == "zoom" && r$follow_crop) {
      at$angle <- NULL
    } else if (all(at$angle == 0)) {
      at$angle <- NULL
    }
    args <- c(
      paste0("width = ", format_num(r$width)),
      if (r$height != r$width) paste0("height = ", format_num(r$height)),
      if (r$units != "um") paste0("units = \"", r$units, "\""),
      if (r$type == "zoom" && !r$follow_crop) "follow_crop = FALSE"
    )
    calls[[length(calls) + 1]] <- mark_call(paste0("mark_", r$type), r$name, args, at)
  }
  for (a in arrows) {
    if (nrow(a$at) == 0) next
    calls[[length(calls) + 1]] <- mark_call("mark_arrows", a$name, character(), a$at)
  }
  calls
}

mark_call <- function(fn, name, args, at) {
  first <- paste0(
    fn, "(", paste(c(encodeString(name, quote = "\""), args), collapse = ", "),
    ", at = tibble::tribble("
  )
  c(first, paste0("  ", format_tribble(at)), "))")
}

# A data frame as the rows of a tribble: aligned columns, strings left and
# numbers right. Positions and angles keep one decimal at most; the gadget
# gives whole pixels.
format_tribble <- function(df) {
  cols <- names(df)
  n <- nrow(df)
  cells <- lapply(cols, function(k) {
    v <- df[[k]]
    if (is.character(v)) encodeString(v, quote = "\"") else ifelse(is.na(v), "NA", format_num(round(v, 1)))
  })
  header <- paste0("~", cols)
  width <- vapply(seq_along(cols), function(j) max(nchar(c(header[j], cells[[j]]))), numeric(1))
  cell <- function(x, j, comma) {
    if (is.character(df[[j]])) {
      formatC(paste0(x, comma), width = -(width[j] + 1))
    } else {
      paste0(formatC(x, width = width[j]), comma)
    }
  }
  line <- function(x, last) {
    commas <- c(rep(",", length(x) - 1), if (last) "" else ",")
    out <- vapply(seq_along(x), function(j) cell(x[j], j, commas[j]), "")
    sub("\\s+$", "", paste(out, collapse = " "))
  }
  rows <- vapply(seq_len(n), function(i) line(vapply(cells, `[`, "", i), i == n), "")
  c(line(header, n == 0), rows)
}

# The code montage_gadget() returns: the assignment that builds the data, to
# paste over the old one. Above it, one line says where it came from and
# how to reopen it: `object` is the variable the gadget was opened on. No
# date or version, so unchanged data gives the same code. When the images
# were given as code rather than a name, they are written as `images`, and
# the attribute `undefined` says so.
new_data_code <- function(calls = list(), inputs = list(), object = "cells") {
  if (is.null(calls)) {
    return(structure(character(), class = "montage_data_code"))
  }
  images <- input_code(inputs$images)
  undefined <- if (is.null(images)) "images"
  start <- sprintf("montage_data(%s)", images %||% "images")
  header <- sprintf("# Data from montage_gadget(%s)", object)
  code <- if (length(calls) == 0) {
    c(header, paste(format_name(object), "<-", start))
  } else {
    pipes <- c(rep(" |>", length(calls) - 1), "")
    body <- unlist(lapply(seq_along(calls), function(i) {
      lines <- calls[[i]]
      lines[length(lines)] <- paste0(lines[length(lines)], pipes[i])
      paste0("  ", lines)
    }))
    c(header, paste(format_name(object), "<-"), paste0("  ", start, " |>"), body)
  }
  structure(code, class = "montage_data_code", object = object, undefined = undefined)
}

# The code of the data's marks.
data_code <- function(data, object = "cells") {
  new_data_code(mark_calls(data$regions, data$arrows), data$inputs, object)
}

# An input given as a name comes back as written; anything else is NULL: it
# can't be written back without losing its comments and formatting.
input_code <- function(expr) {
  if (is.symbol(expr)) as.character(expr)
}

# A name as R code: backticks where it isn't a syntactic name.
format_name <- function(x) if (make.names(x) == x) x else paste0("`", x, "`")

#' @export
print.montage_data_code <- function(x, ...) {
  if (length(x) == 0) {
    cat("No changes\n")
  } else {
    cat(unclass(x), sep = "\n")
  }
  invisible(x)
}
