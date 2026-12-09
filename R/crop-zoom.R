#' Crop the images
#'
#' `add_crop()` shows the crop marked in the data ([mark_crop()]) instead of
#' the full image. Its size is the same for all images, so all panels share
#' the same magnification; its position and angle come from the data, per
#' image.
#'
#' `width`, `height` and `angle` override the data for all images, for fast
#' iteration in the script: the region keeps each image's center, and a side
#' that isn't given keeps the data's size. An `angle` also rotates the zooms
#' that rotate with the crop.
#'
#' Display ranges are always computed from the full images, so moving a crop
#' doesn't change brightness. Rotated regions are sampled with bilinear
#' interpolation, at the original pixel size. All regions must lie within
#' their images.
#'
#' @param montage A [tidymontage()] object.
#' @param name Name of the crop in the data. `NULL` (the default) takes the
#'   crop of the data.
#' @param width,height Size of the region, overriding the data's for all
#'   images. `NULL` (the default) keeps the data's.
#' @param units Units of `width` and `height`: `"um"` (micrometres) or `"px"`
#'   (pixels). `NULL` (the default) takes the units of the data's region,
#'   which a side that isn't given keeps.
#' @param angle Rotation in degrees, counterclockwise, overriding the data's
#'   angles for all images, e.g. `0` to show all regions upright. `NULL` (the
#'   default) keeps the data's.
#'
#' @returns The montage with the crop step added.
#' @examples
#' \dontrun{
#' tidymontage(cells) |> add_crop()
#'
#' # smaller, and upright on all images
#' tidymontage(cells) |> add_crop(width = 30, angle = 0)
#' }
#' @export
add_crop <- function(montage, name = NULL, width = NULL, height = NULL, units = NULL, angle = NULL) {
  check_tidymontage(montage)
  region <- find_region(montage, "crop", name)
  view <- view_overrides(region$name, width, height, units, angle)
  add_step(montage, new_step("add_crop", view))
}

#' Add a blow-up of a region
#'
#' `add_zoom()` adds a zoom marked in the data ([mark_zoom()]) as a new view
#' of the montage: an enlarged region of each image, shown as panels of
#' their own. Map `view` to `x` or `y` in the layout to show them next to the
#' main panels, or choose them with `layout_grid(view = "zoom")`. A box marks
#' the region on the main panels.
#'
#' As for [add_crop()], the size is the same for all images, so all
#' blow-ups share one magnification, and `width`, `height` and `angle`
#' override the data for all images. With [add_crop()], every zoom must lie
#' within the crop of each image; a zoom reaching beyond it is an error.
#'
#' Call `add_zoom()` again for more zooms. With two or more, they are numbered
#' in the order they were added: the number is shown in the top-left corner of
#' each box and of each panel of that zoom.
#'
#' @inheritParams add_crop
#' @param name Name of the zoom in the data, which is also the name of its
#'   view. `NULL` (the default) takes the zoom of the data, if it has only
#'   one.
#' @param angle Rotation in degrees, counterclockwise, overriding the data's
#'   angles for all images. `NULL` (the default) keeps the data's: on each
#'   image, the zoom's own angle, or the crop's where the zoom has none
#'   ([mark_zoom()]).
#' @param box Where to draw the box that marks the region on the main panels:
#'   on `"all"` panels, only on `"merge"` panels, or `"none"`.
#' @param label Label shown in the box and in the zoom panels. By default the
#'   number of the zoom if the montage has several, otherwise none. A string
#'   sets your own label; `NA` shows none.
#'
#' @returns The montage with the zoom step added.
#' @examples
#' \dontrun{
#' tidymontage(cells) |>
#'   add_crop() |>
#'   add_zoom("zoom") |>
#'   adjust_layout(x = channel, y = view)
#'
#' # two numbered zooms
#' tidymontage(cells) |>
#'   add_zoom("synapse") |>
#'   add_zoom("soma")
#' }
#' @export
add_zoom <- function(montage, name = NULL, width = NULL, height = NULL, units = NULL, angle = NULL,
                     box = c("all", "merge", "none"), label = NULL) {
  check_tidymontage(montage)
  region <- find_region(montage, "zoom", name)
  used <- unlist(lapply(montage$steps, function(s) if (s$type == "add_zoom") s$params$name))
  if (region$name %in% used) {
    cli::cli_abort("The zoom {.val {region$name}} is added already.")
  }
  view <- view_overrides(region$name, width, height, units, angle)
  view$box <- rlang::arg_match(box)
  if (!is.null(label) && !(length(label) == 1 && (is.na(label) || is.character(label)))) {
    cli::cli_abort("{.arg label} must be a single string or {.code NA}.")
  }
  view$label <- if (is.null(label)) NULL else as.character(label)
  add_step(montage, new_step("add_zoom", view))
}

# The region of the montage's data with this name and type, or the only one of
# that type.
find_region <- function(montage, type, name, call = rlang::caller_env()) {
  regions <- Filter(function(r) r$type == type, montage$data$regions)
  verb <- paste0("mark_", type)
  if (is.null(name)) {
    if (length(regions) == 1) {
      return(regions[[1]])
    }
    if (length(regions) == 0) {
      cli::cli_abort(c(
        "The data has no {type}.",
        "i" = "Mark it with {.fn montage_gadget} or {.fn {verb}}."
      ), call = call)
    }
    cli::cli_abort(c(
      "The data has several zooms; which one?",
      "i" = "Give its name: {.val {names(regions)}}."
    ), call = call)
  }
  if (!rlang::is_string(name) || is.na(name)) {
    cli::cli_abort("{.arg name} must be a single string.", call = call)
  }
  if (is.null(regions[[name]])) {
    cli::cli_abort(c(
      "The data has no {type} {.val {name}}.",
      "i" = if (length(regions) > 0) "Marked: {.val {names(regions)}}." else "Mark it with {.fn montage_gadget} or {.fn {verb}}."
    ), call = call)
  }
  regions[[name]]
}

view_overrides <- function(name, width, height, units, angle, call = rlang::caller_env()) {
  for (arg in c("width", "height")) {
    v <- get(arg)
    if (!is.null(v) && (!is.numeric(v) || length(v) != 1 || is.na(v) || v <= 0)) {
      cli::cli_abort("{.arg {arg}} must be a single positive number.", call = call)
    }
  }
  if (!is.null(units)) units <- rlang::arg_match(units, c("um", "px"), error_call = call)
  if (!is.null(angle) && (!is.numeric(angle) || length(angle) != 1 || !is.finite(angle))) {
    cli::cli_abort("{.arg angle} must be a single number (degrees).", call = call)
  }
  list(name = name, width = width, height = height, units = units, angle = angle)
}

format_view_step <- function(x, verb) {
  p <- x$params
  args <- c(
    encodeString(p$name, quote = "\""),
    if (!is.null(p$width)) paste0("width = ", format_num(p$width)),
    if (!is.null(p$height)) paste0("height = ", format_num(p$height)),
    if (!is.null(p$units)) paste0("units = \"", p$units, "\""),
    if (!is.null(p$angle)) paste0("angle = ", format_num(p$angle)),
    if (!is.null(p$box) && p$box != "all") paste0("box = \"", p$box, "\""),
    if (!is.null(p$label)) paste0("label = ", if (is.na(p$label)) "NA" else encodeString(p$label, quote = "\""))
  )
  paste0(verb, "(", paste(args, collapse = ", "), ")")
}

#' @export
format.tidymontage_step_add_crop <- function(x, ...) format_view_step(x, "add_crop")

#' @export
format.tidymontage_step_add_zoom <- function(x, ...) format_view_step(x, "add_zoom")
