#' Add arrowheads that point at locations
#'
#' Adds arrowheads that mark locations in the images, such as a vesicle or a
#' contact site. An arrowhead belongs to an image, not to a channel: it is
#' drawn at the same place in every panel of that image, in each channel and
#' in merges and overlaps. Crops and zooms show it wherever its tip falls
#' inside their region.
#'
#' Each arrowhead is a filled triangle whose tip is at the given position. All
#' arrowheads point in the same direction, from the lower right to the upper
#' left at 45 degrees, and have the same size in every panel. By default they
#' contrast with the panel: white on dark panels, black on light ones.
#'
#' The positions come from the data ([mark_arrows()]), in sets by name.
#' Calling `add_arrows()` again adds further sets.
#'
#' @param montage A [tidymontage()] object.
#' @param name Name of the set of arrowheads in the data. `NULL` (the
#'   default) takes the set of the data, if it has only one.
#' @param size Length of an arrowhead in mm.
#' @param color Colour of the arrowheads. `NULL` (the default) picks white or
#'   black, whichever contrasts with the panel.
#'
#' @returns The montage with the arrow step added.
#' @examples
#' \dontrun{
#' tidymontage(cells) |> add_arrows("vesicles")
#' }
#' @export
add_arrows <- function(montage, name = NULL, size = 2, color = NULL) {
  check_tidymontage(montage)
  sets <- montage$data$arrows
  if (is.null(name)) {
    if (length(sets) != 1) {
      cli::cli_abort(c(
        if (length(sets) == 0) "The data has no arrowheads." else "The data has several sets of arrowheads; which one?",
        "i" = if (length(sets) == 0) "Mark them with {.fn montage_gadget} or {.fn mark_arrows}." else "Give its name: {.val {names(sets)}}."
      ))
    }
    name <- names(sets)
  } else if (!rlang::is_string(name) || is.null(sets[[name]])) {
    cli::cli_abort(c(
      "The data has no arrowheads {.val {name}}.",
      "i" = if (length(sets) > 0) "Marked: {.val {names(sets)}}." else "Mark them with {.fn montage_gadget} or {.fn mark_arrows}."
    ))
  }
  check_number(size, "size")
  if (!is.null(color)) check_color(color, "color")
  add_step(montage, new_step("add_arrows", list(name = name, size = size, color = color)))
}

#' @export
format.tidymontage_step_add_arrows <- function(x, ...) {
  p <- x$params
  args <- c(
    encodeString(p$name, quote = "\""),
    if (p$size != 2) paste0("size = ", p$size),
    if (!is.null(p$color)) paste0("color = \"", p$color, "\"")
  )
  paste0("add_arrows(", paste(args, collapse = ", "), ")")
}

# Arrow tips on the panels, in mm, with the panel each one is clipped to.
# Tips outside the region a panel shows are left out. In rotated regions the
# tips move with the image, but arrowheads keep pointing up-left on the page.
montage_arrows <- function(space, panels, images, arrows) {
  if (length(arrows) == 0) {
    return(NULL)
  }
  out <- list()
  for (i in seq_len(nrow(panels))) {
    row <- space$data[panels$.row[i], , drop = FALSE]
    for (a in arrows) {
      # 0-based pixel coordinates of the full image; pixel k spans [k, k + 1]
      at <- a$at[a$at$file == basename(row$filepath), , drop = FALSE]
      if (nrow(at) == 0) next
      pt <- panel_point(panels, i, at$x, at$y)
      x <- pt$x
      y <- pt$y
      inside <- x >= panels$xmin[i] & x <= panels$xmax[i] & y >= panels$ymin[i] & y <= panels$ymax[i]
      if (!any(inside)) next
      out[[length(out) + 1]] <- data.frame(
        panel = i, x = x[inside], y = y[inside], size = a$size,
        color = a$color %||% ink_on(panels$.background[i])
      )
    }
  }
  if (length(out) == 0) {
    return(NULL)
  }
  do.call(rbind, out)
}

# Corners of an arrowhead (mm, y down): the tip, then the two corners of its
# base, which lies down and to the right of the tip.
arrowhead_polygon <- function(x, y, size) {
  d <- c(1, 1) / sqrt(2) # from the tip into the arrowhead
  n <- c(1, -1) / sqrt(2) # across it
  half <- size * 0.3
  list(
    x = c(x, x + size * d[1] + half * n[1], x + size * d[1] - half * n[1]),
    y = c(y, y + size * d[2] + half * n[2], y + size * d[2] - half * n[2])
  )
}
