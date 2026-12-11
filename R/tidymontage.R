#' Start a montage
#'
#' `tidymontage()` turns montage data ([montage_data()]) into a montage. Like
#' `tidyplot()` in tidyplots, it takes the mapping and the size; `add_*()` and
#' `adjust_*()` verbs then add merges, crops, zooms, scale bars and more.
#' Nothing is read from disk until the montage is printed or saved.
#'
#' The data decides *which* images are shown and where crops, zooms and
#' arrowheads are: select planes with `filter()` and project z-stacks with
#' `summarise(img = max(img))`, and mark positions with [montage_gadget()].
#' Everything visual is decided by the montage.
#'
#' Columns mapped to `x` and `y` (such as `condition`) arrange blocks of
#' panels. Within each block, the layout arranges channels and views (see
#' [layout_grid()]); in the grid, map `channel` or `view` to `x` or `y` to
#' place them yourself. Merges and zooms added later become levels of
#' `channel` and `view`. Each panel must show exactly one image.
#'
#' @param data Data from [montage_data()].
#' @param x,y Columns mapped to the columns (`x`) and rows (`y`) of the montage:
#'   a bare name such as `condition`, or several with `c()` (the first one
#'   varies slowest). In the grid layout, `channel` and `view` can be mapped
#'   too.
#' @param ... Choose and order the levels of panel dimensions, for example
#'   `channel = c("GFP", "DAPI")` or `condition = "ctrl"`.
#' @param layout `"grid"` (the default) or `"hero"`, or a layout created with
#'   [layout_grid()] or [layout_hero()].
#' @param gap Gap between panels in mm. `NULL` (the default) uses
#'   [tidymontage_options()], or 1.
#' @param width,height,units Size of the box the panel grid fits into, see
#'   [adjust_size()]: if only one side is given, the other is free; if
#'   neither, both come from [tidymontage_options()], or 90 x 90 mm.
#'
#' @returns A `tidymontage` object. Printing it draws the montage.
#'
#' @examples
#' \dontrun{
#' images <- read_images(c("ctrl.ome.tif", "ko.ome.tif")) |>
#'   dplyr::mutate(condition = ifelse(grepl("ctrl", filepath), "ctrl", "ko"))
#'
#' cells <- montage_data(images)
#' tidymontage(cells, x = condition)
#' }
#'
#' @export
tidymontage <- function(data, x = NULL, y = NULL, ..., layout = "grid", gap = NULL,
                        width = NULL, height = NULL, units = NULL) {
  check_montage_data(data)
  images <- data$images
  x <- dims_from_quo(rlang::enquo(x), images, arg = "x")
  y <- dims_from_quo(rlang::enquo(y), images, arg = "y")
  check_xy(x, y)
  units <- units %||% option_units()
  units <- rlang::arg_match(units, c("mm", "cm", "in"))
  setup <- list(
    x = x,
    y = y,
    levels = check_levels(quos_levels(rlang::enquos(...)), images),
    layout = as_layout(layout),
    gap = check_gap(gap %||% option_gap()),
    size = with(box_size(width, height), size_spec(width, height, units))
  )
  new_tidymontage(images = images, setup = setup, data = data)
}

# `data` holds the marks (regions, arrows); its images are `images`.
new_tidymontage <- function(images, setup = default_setup(), steps = list(),
                            data = new_montage_data(images)) {
  data$images <- NULL
  structure(list(images = images, data = data, setup = setup, steps = steps), class = "tidymontage")
}

default_setup <- function() {
  list(
    x = character(), y = character(), levels = list(), layout = layout_grid(), gap = 1,
    size = size_spec(90, 90, "mm")
  )
}

#' Test if an object is a tidymontage
#'
#' @param x An object.
#' @returns `TRUE` if `x` is a `tidymontage` object, otherwise `FALSE`.
#' @export
is_tidymontage <- function(x) {
  inherits(x, "tidymontage")
}

# Input checks -----------------------------------------------------------------

required_image_cols <- c("filepath", "channel", "img")

check_images <- function(images, call = rlang::caller_env()) {
  if (!is.data.frame(images)) {
    cli::cli_abort(
      "{.arg images} must be a data frame, not {.obj_type_friendly {images}}.",
      call = call
    )
  }
  missing <- setdiff(required_image_cols, names(images))
  if (length(missing) > 0) {
    cli::cli_abort(
      c(
        "{.arg images} must contain the column{?s} {.field {required_image_cols}}.",
        "x" = "Missing: {.field {missing}}."
      ),
      call = call
    )
  }
  if (!is_img(images$img)) {
    cli::cli_abort(
      c(
        "Column {.field img} must be an image vector, not {.obj_type_friendly {images$img}}.",
        "i" = "Create images with {.fn read_images}."
      ),
      call = call
    )
  }
  if (!is.character(images$filepath)) {
    cli::cli_abort(
      "Column {.field filepath} must be a character vector, not {.obj_type_friendly {images$filepath}}.",
      call = call
    )
  }
  if ("view" %in% names(images)) {
    cli::cli_abort(
      "{.arg images} can't have a column named {.field view}: it is reserved for the montage views.",
      call = call
    )
  }
  invisible(images)
}

check_tidymontage <- function(x, arg = rlang::caller_arg(x), call = rlang::caller_env()) {
  if (!is_tidymontage(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be a {.cls tidymontage} object, not {.obj_type_friendly {x}}.",
      call = call
    )
  }
  invisible(x)
}
