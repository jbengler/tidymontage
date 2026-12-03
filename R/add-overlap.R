#' Show where channels overlap
#'
#' Adds a panel that shows where channels coincide: a single-colour image that
#' is bright only where all member channels are bright. It is computed as the
#' minimum of the members' display-scaled intensities (0 to 1 within their
#' display ranges), so it is "as bright as the weakest channel". Like a merge,
#' an overlap is a new, virtual channel that can be placed in the layout like
#' any other channel.
#'
#' The overlap keeps the 0-1 scale it inherits and is not stretched again, so
#' a faint overlap looks faint. Because it depends on the display ranges, keep
#' them linked (the default of [adjust_exposure()]) when comparing conditions.
#'
#' @inheritParams add_merge
#' @param name Name of the overlap, as it appears in the layout and in labels.
#' @param color Colour of the overlap. `"black"` shows it inverted, as dark
#'   signal on white. A colormap made with [lut()], such as `lut("inferno")`,
#'   colours the overlap by its strength.
#' @param threshold Optional threshold between 0 and 1 on the overlap
#'   intensity: pixels below it are shown as background. `NULL` (the default)
#'   shows the overlap as it is.
#'
#' @returns The montage with the overlap step added.
#' @examples
#' \dontrun{
#' montage |>
#'   add_overlap(GFP, Cy3, color = "yellow")
#' }
#' @export
add_overlap <- function(montage, ..., name = "overlap", color = "white", threshold = NULL) {
  check_tidymontage(montage)
  call <- rlang::current_env()
  channels <- virtual_members(rlang::enquos(...), montage, name, "overlap", call)
  check_color_or_lut(color, cli::format_inline("{.arg color}"))
  if (!is.null(threshold) && (!is.numeric(threshold) || length(threshold) != 1 || is.na(threshold) ||
    threshold < 0 || threshold > 1)) {
    cli::cli_abort("{.arg threshold} must be a single number between 0 and 1, or {.code NULL}.")
  }
  add_step(montage, new_step("add_overlap", list(
    channels = channels, name = name, color = color, threshold = threshold
  )))
}

#' @export
format.tidymontage_step_add_overlap <- function(x, ...) {
  p <- x$params
  args <- c(
    format_channel_names(p$channels),
    paste0("name = \"", p$name, "\""),
    if (!identical(p$color, "white")) paste0("color = ", format_color(p$color)),
    if (!is.null(p$threshold)) paste0("threshold = ", p$threshold)
  )
  paste0("add_overlap(", paste(args, collapse = ", "), ")")
}
