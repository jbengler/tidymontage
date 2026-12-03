#' Rename channels and views in the figure
#'
#' `rename_channels()` and `rename_views()` change the names shown in the
#' figure: headers, the labels of hero side panels, the colour legend and
#' previews. They don't change the channels and views themselves, so all
#' other steps keep referring to them by their original names, before or
#' after the rename in the pipe. Typically, channels keep the fluorophore
#' names from the microscope metadata in code, and the figure shows what was
#' stained: `rename_channels(DAPI = "DNA", Cy3 = "Tom20")`.
#'
#' Calling them again adds to earlier renames; a later rename of the same
#' channel or view wins. Merges and overlaps are channels too, and can be
#' renamed like any other.
#'
#' @param montage A [tidymontage()] object.
#' @param ... Name-value pairs: the original name of a channel or view, and
#'   the name to show. Write names with spaces as strings or in backticks, e.g.
#'   `"Alexa Fluor 488" = "Tom20"`.
#'
#' @returns The montage with the rename step added.
#' @examples
#' \dontrun{
#' montage |>
#'   add_merge(Cy3, "Alexa Fluor 488", DAPI) |>
#'   rename_channels(Cy3 = "Tom20", "Alexa Fluor 488" = "HA", DAPI = "DNA", merge = "Merge") |>
#'   rename_views(crop = "Overview", zoom = "Inset")
#' }
#' @export
rename_channels <- function(montage, ...) {
  check_tidymontage(montage)
  add_step(montage, new_step("rename_channels", check_renames(rlang::list2(...), "channel")))
}

#' @rdname rename_channels
#' @export
rename_views <- function(montage, ...) {
  check_tidymontage(montage)
  add_step(montage, new_step("rename_views", check_renames(rlang::list2(...), "view")))
}

check_renames <- function(x, what, call = rlang::caller_env()) {
  if (length(x) == 0 || !rlang::is_named(x)) {
    example <- if (what == "channel") "DAPI = \"DNA\"" else "zoom = \"Inset\""
    cli::cli_abort(
      "All arguments in {.arg ...} must be named with a {what}, e.g. {.code {example}}.",
      call = call
    )
  }
  ok <- vapply(x, function(v) rlang::is_string(v) && nzchar(v), logical(1))
  if (!all(ok)) {
    cli::cli_abort("New {what} names must be single non-empty strings.", call = call)
  }
  lapply(x, as.character)
}

#' @export
format.tidymontage_step_rename_channels <- function(x, ...) format_renames(x$params, "rename_channels")

#' @export
format.tidymontage_step_rename_views <- function(x, ...) format_renames(x$params, "rename_views")

format_renames <- function(p, verb) {
  args <- vapply(names(p), function(nm) {
    key <- if (make.names(nm) == nm) nm else paste0("`", nm, "`")
    paste0(key, " = \"", p[[nm]], "\"")
  }, character(1))
  paste0(verb, "(", paste(args, collapse = ", "), ")")
}

# Shown names of channels or views: the rename if there is one, else the
# name itself.
relabel <- function(x, labels) {
  x <- as.character(x)
  if (length(labels) == 0) {
    return(x)
  }
  hit <- x %in% names(labels)
  x[hit] <- unname(labels[x[hit]])
  x
}

# Check renames against the channels and views of the montage: they must
# exist, and the shown names must stay distinct.
check_relabels <- function(labels, levels, what, call) {
  unknown <- setdiff(names(labels), levels)
  if (length(unknown) > 0) {
    cli::cli_abort(
      c(
        "Can't rename unknown {what}{?s} {.val {unknown}}.",
        "i" = "{tools::toTitleCase(what)}s: {.val {levels}}."
      ),
      call = call
    )
  }
  shown <- relabel(levels, labels)
  dup <- unique(shown[duplicated(shown)])
  if (length(dup) > 0) {
    cli::cli_abort(
      "Two {what}s would be shown as {.val {dup[1]}}. Give them different names.",
      call = call
    )
  }
  invisible()
}

# Apply renames to the text of the panel space: header grids and the labels
# of hero side panels. Panels keep the original names.
relabel_space <- function(space, spec, images, views, call) {
  ch <- spec$channel_labels
  vw <- spec$view_labels
  if (length(ch) > 0) {
    check_relabels(ch, unique(c(as.character(images$channel), names(spec$merges))), "channel", call)
  }
  if (length(vw) > 0) {
    check_relabels(vw, names(views), "view", call)
  }
  for (g in c("col_grid", "row_grid")) {
    grid <- space[[g]]
    if (is.null(grid)) next
    if ("channel" %in% names(grid)) grid$channel <- relabel(grid$channel, ch)
    if ("view" %in% names(grid)) grid$view <- relabel(grid$view, vw)
    space[[g]] <- grid
  }
  if (".label" %in% names(space$panels)) {
    labels <- if (identical(space$side_dim, "view")) vw else ch
    side <- !is.na(space$panels$.label)
    space$panels$.label[side] <- relabel(space$panels$.label[side], labels)
  }
  space
}
