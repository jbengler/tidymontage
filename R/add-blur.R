#' Smooth images with a Gaussian blur
#'
#' `add_blur()` smooths the images shown, to reduce noise, typically in
#' strongly enlarged zooms. It applies a Gaussian filter, as *Process >
#' Filters > Gaussian Blur* does in Fiji, to all images of the chosen views and
#' channels, so that every condition is treated alike. Display ranges are still
#' computed from the raw images, so blurred panels stay comparable with the
#' others; blur flattens bright peaks, so they can look a little dimmer.
#'
#' Unlike most other steps, a blur changes pixel values. Journals accept
#' it for display if it is applied to all images that are compared and
#' reported in the methods (for example "a Gaussian blur with a sigma of
#' 0.05 µm was applied to the insets"). Don't use blurred images for
#' quantification. The step is part of the montage's recipe, which you can
#' print to see it.
#'
#' A montage has one blur setting: calling `add_blur()` again replaces the
#' earlier one.
#'
#' @param montage A [tidymontage()] object.
#' @param sigma Standard deviation of the Gaussian, in `units`. `0` switches
#'   blurring off.
#' @param units Units of `sigma`: `"um"` (micrometres, needs a known pixel
#'   size), which smooths images with different pixel sizes equally, or
#'   `"px"` (pixels).
#' @param view,channel Views and channels to blur, e.g. `view = "zoom"`.
#'   `NULL` (the default) blurs all. Merges show their blurred member
#'   channels; choosing a merge blurs all its members in that merge.
#'
#' @returns The montage with the blur step added.
#' @examples
#' \dontrun{
#' montage |>
#'   add_zoom(width = 15) |>
#'   add_blur(sigma = 0.05, view = "zoom")
#' }
#' @export
add_blur <- function(montage, sigma, units = c("um", "px"), view = NULL, channel = NULL) {
  check_tidymontage(montage)
  if (!is.numeric(sigma) || length(sigma) != 1 || !is.finite(sigma) || sigma < 0) {
    cli::cli_abort("{.arg sigma} must be a single number, 0 or more.")
  }
  units <- rlang::arg_match(units)
  view <- if (!missing(view)) expr_levels(rlang::enexpr(view), rlang::caller_env())
  channel <- if (!missing(channel)) expr_levels(rlang::enexpr(channel), rlang::caller_env())
  add_step(montage, new_step("add_blur", list(sigma = sigma, units = units, view = view, channel = channel)))
}

#' @export
format.tidymontage_step_add_blur <- function(x, ...) {
  p <- x$params
  quoted <- function(v) {
    v <- paste0("\"", v, "\"")
    if (length(v) == 1) v else paste0("c(", paste(v, collapse = ", "), ")")
  }
  args <- c(
    paste0("sigma = ", p$sigma),
    if (p$units != "um") paste0("units = \"", p$units, "\""),
    if (!is.null(p$view)) paste0("view = ", quoted(p$view)),
    if (!is.null(p$channel)) paste0("channel = ", quoted(p$channel))
  )
  paste0("add_blur(", paste(args, collapse = ", "), ")")
}

# Check the views and channels a blur refers to, when the montage is built.
check_blur <- function(blur, channels, views, call) {
  if (is.null(blur)) {
    return(invisible())
  }
  for (what in c("view", "channel")) {
    known <- if (what == "view") views else channels
    unknown <- setdiff(blur[[what]], known)
    if (length(unknown) > 0) {
      cli::cli_abort(
        c(
          "{.fn add_blur} refers to unknown {what}{?s} {.val {unknown}}.",
          "i" = "{tools::toTitleCase(what)}s: {.val {known}}."
        ),
        call = call
      )
    }
  }
  invisible()
}

# The sigma in pixels for one source image of panel i, or 0 for no blur.
blur_sigma_px <- function(blur, panel_view, panel_channel, source_channel, node, call) {
  if (is.null(blur) || blur$sigma == 0) {
    return(0)
  }
  if (!is.null(blur$view) && !panel_view %in% blur$view) {
    return(0)
  }
  if (!is.null(blur$channel) && !any(c(panel_channel, source_channel) %in% blur$channel)) {
    return(0)
  }
  if (blur$units == "px") {
    return(blur$sigma)
  }
  if (is.na(node$pixel_size)) {
    cli::cli_abort(
      c(
        "{.fn add_blur} has a sigma in micrometres, but an image of {.val {source_channel}} has no known pixel size.",
        "i" = "Use {.code units = \"px\"}."
      ),
      call = call
    )
  }
  blur$sigma / node$pixel_size
}

# Gaussian blur of a matrix, separably along rows and columns. Edge pixels are
# repeated beyond the border.
blur_matrix <- function(m, sigma) {
  r <- ceiling(3 * sigma)
  if (sigma <= 0 || r < 1) {
    return(m)
  }
  k <- stats::dnorm(-r:r, sd = sigma)
  k <- k / sum(k)
  h <- nrow(m)
  w <- ncol(m)
  out <- 0
  for (t in seq_along(k)) {
    out <- out + k[t] * m[pmin(pmax(seq_len(h) + t - r - 1, 1), h), , drop = FALSE]
  }
  m <- out
  out <- 0
  for (t in seq_along(k)) {
    out <- out + k[t] * m[, pmin(pmax(seq_len(w) + t - r - 1, 1), w), drop = FALSE]
  }
  out
}

# The pixels of panel i, blurred: only the region shown plus a margin of
# 3 sigma is filtered, so edges look as in a blurred full image.
blurred_panel_pixels <- function(m, panels, i, sigma) {
  r <- region_of_panel(panels, i)
  k <- region_corners(r)
  margin <- ceiling(3 * sigma) + 1
  x0 <- max(floor(min(k$x)) - margin, 0)
  x1 <- min(ceiling(max(k$x)) + margin, ncol(m))
  y0 <- max(floor(min(k$y)) - margin, 0)
  y1 <- min(ceiling(max(k$y)) + margin, nrow(m))
  sub <- blur_matrix(m[(y0 + 1):y1, (x0 + 1):x1, drop = FALSE], sigma)
  # the same region, in the coordinates of the blurred block
  p <- panels[i, , drop = FALSE]
  p$.x0 <- p$.x0 - x0
  p$.x1 <- p$.x1 - x0
  p$.cx <- p$.cx - x0
  p$.y0 <- p$.y0 - y0
  p$.y1 <- p$.y1 - y0
  p$.cy <- p$.cy - y0
  panel_pixels(sub, p, 1)
}

region_of_panel <- function(panels, i) {
  r <- c(panels$.x0[i], panels$.x1[i], panels$.y0[i], panels$.y1[i])
  attr(r, "cx") <- panels$.cx[i]
  attr(r, "cy") <- panels$.cy[i]
  attr(r, "angle") <- panels$.angle[i]
  r
}
