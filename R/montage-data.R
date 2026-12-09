#' The data of a montage
#'
#' Holds what is decided by looking at the images: the images, and where the
#' crop, the zooms and the arrowheads are on each of them ([mark_crop()],
#' [mark_zoom()], [mark_arrows()]). [tidymontage()] makes a figure from it,
#' which only says how to show what the data holds: one data object can feed
#' several figures.
#'
#' The usual way to mark positions is [montage_gadget()]: its "Copy code"
#' prints the whole assignment, `montage_data()` and the `mark_*()` calls, to
#' paste over the old one. Define `images` above it as a variable: the
#' printed code repeats the name it was given, and can't write back the code
#' that made it.
#'
#' Marks refer to images by their file name (without folder), so file names
#' must be unique, and each file must hold one image series. Select planes
#' and project z-stacks before `montage_data()`, or later with dplyr verbs on
#' the data: `filter()`, `mutate()`, `arrange()` and `summarise()` work on
#' its images and keep the marks.
#'
#' @param images A data frame of images, usually from [read_images()]. Must
#'   contain the columns `filepath`, `channel` and `img`.
#'
#' @returns A `montage_data` object.
#' @examples
#' \dontrun{
#' images <- read_images("cells") |>
#'   dplyr::summarise(img = max(img), .by = c(filepath, channel))
#'
#' # Data from montage_gadget(cells)
#' cells <-
#'   montage_data(images) |>
#'   mark_crop("crop", width = 40, at = tibble::tribble(
#'     ~file,           ~x,  ~y,
#'     "ctrl.ome.tif", 512, 480,
#'     "ko.ome.tif",   430, 505
#'   ))
#'
#' # montage_gadget(cells)
#'
#' tidymontage(cells) |>
#'   add_crop("crop")
#' }
#' @export
montage_data <- function(images) {
  # how the images were given, for the code montage_gadget() prints
  inputs <- list(images = substitute(images))
  check_images(images)
  new_montage_data(tibble::as_tibble(images), inputs = inputs)
}

new_montage_data <- function(images, regions = list(), arrows = list(), inputs = list(),
                             call = rlang::caller_env()) {
  check_data_files(images, call)
  structure(
    list(
      images = images,
      # crop and zooms by name: list(name, type, width, height, units, at),
      # `at` a data frame of file, x, y, angle (NA: a zoom rotates with the
      # crop on that image)
      regions = regions,
      # arrowhead sets by name: list(name, at), `at` a data frame of file, x, y
      arrows = arrows,
      inputs = inputs
    ),
    class = "montage_data"
  )
}

#' Test if an object is montage data
#'
#' @param x An object.
#' @returns `TRUE` if `x` is from [montage_data()], otherwise `FALSE`.
#' @export
is_montage_data <- function(x) {
  inherits(x, "montage_data")
}

check_montage_data <- function(x, arg = rlang::caller_arg(x), call = rlang::caller_env()) {
  if (is_montage_data(x)) {
    return(invisible(x))
  }
  if (is_tidymontage(x)) {
    cli::cli_abort(c(
      "{.arg {arg}} must be data from {.fn montage_data}, not a figure from {.fn tidymontage}.",
      "i" = "Marks belong to the data: mark it there, then make the figure again with {.fn tidymontage}."
    ), call = call)
  }
  if (is.data.frame(x)) {
    cli::cli_abort(c(
      "{.arg {arg}} must be data from {.fn montage_data}, not a data frame.",
      "i" = "Wrap the images first: {.code tidymontage(montage_data(images))}."
    ), call = call)
  }
  cli::cli_abort("{.arg {arg}} must be data from {.fn montage_data}, not {.obj_type_friendly {x}}.", call = call)
}

# Files ---------------------------------------------------------------------------
#
# Marks refer to images by file name. All images of a file share its size
# and pixel size.

check_data_files <- function(images, call = rlang::caller_env()) {
  files <- unique(images$filepath)
  dup <- unique(basename(files)[duplicated(basename(files))])
  if (length(dup) > 0) {
    cli::cli_abort(c(
      "File name{?s} {.file {dup}} {?is/are} used in more than one folder.",
      "i" = "Marks refer to images by file name; rename the files to tell them apart."
    ), call = call)
  }
  if ("series" %in% names(images)) {
    n <- tapply(images$series, images$filepath, function(s) length(unique(s)))
    several <- names(n)[n > 1]
    if (length(several) > 0) {
      cli::cli_abort(c(
        "{.file {basename(several)}} hold{?s/} several image series.",
        "i" = "Marks refer to images by file: {.fn filter} one series, or save each series as a file of its own."
      ), call = call)
    }
  }
  invisible(images)
}

# One row per file: its name, path, size in pixels and pixel size.
data_files <- function(images) {
  first <- !duplicated(images$filepath)
  nodes <- lapply(vctrs::vec_data(images$img[first]), `[[`, "node")
  tibble::tibble(
    file = basename(images$filepath[first]),
    filepath = images$filepath[first],
    size_x = vapply(nodes, function(n) as.numeric(n$size_x), numeric(1)),
    size_y = vapply(nodes, function(n) as.numeric(n$size_y), numeric(1)),
    pixel_size = vapply(nodes, function(n) as.numeric(n$pixel_size), numeric(1)),
    node = nodes
  )
}

# Printing ---------------------------------------------------------------------

#' @export
print.montage_data <- function(x, ...) {
  cat(format(x), sep = "\n")
  if (length(x$regions) == 0 && length(x$arrows) == 0) {
    cli::cli_inform(c("i" = "Nothing marked yet: mark positions with {.fn montage_gadget}."))
  }
  invisible(x)
}

#' @export
format.montage_data <- function(x, ...) {
  images <- x$images
  n_files <- length(unique(images$filepath))
  n_channels <- length(unique(images$channel))
  out <- paste0(
    "<montage_data> ", nrow(images), " ", plural(nrow(images), "image"), " from ",
    n_files, " ", plural(n_files, "file"), ", ",
    n_channels, " ", plural(n_channels, "channel")
  )
  regions <- vapply(x$regions, function(r) {
    size <- paste0(format_num(r$width), " x ", format_num(r$height), " ", r$units)
    n <- sum(is.na(r$at$angle))
    follow <- if (r$type != "zoom" || n == 0) "" else if (n == nrow(r$at)) ", rotates with the crop" else
      paste0(", rotates with the crop on ", n, " of ", nrow(r$at), " images")
    paste0("  ", r$type, " ", encodeString(r$name, quote = "\""), ": ", size, follow)
  }, character(1))
  arrows <- vapply(x$arrows, function(a) {
    paste0("  arrows ", encodeString(a$name, quote = "\""), ": ", nrow(a$at), " ", plural(nrow(a$at), "arrowhead"))
  }, character(1))
  c(out, unname(regions), unname(arrows))
}

format_num <- function(x) format(x, trim = TRUE, drop0trailing = TRUE)

# dplyr verbs ------------------------------------------------------------------
#
# Verbs work on the images and keep the marks. Registered when dplyr is loaded
# (see zzz.R).

data_verb <- function(verb) {
  force(verb)
  function(.data, ...) {
    fn <- utils::getFromNamespace(verb, "dplyr")
    images <- fn(.data$images, ...)
    check_images(images, call = rlang::call2(verb))
    .data$images <- tibble::as_tibble(images)
    check_data_files(.data$images, call = rlang::call2(verb))
    .data
  }
}

filter.montage_data <- data_verb("filter")
mutate.montage_data <- data_verb("mutate")
arrange.montage_data <- data_verb("arrange")
summarise.montage_data <- data_verb("summarise")
