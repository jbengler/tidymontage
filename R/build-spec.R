# Steps -> specification, and the views of a montage.

default_exposure <- function() {
  list(
    min = list(type = "percentile", value = 0.1),
    max = list(type = "percentile", value = 99.9),
    by = "channel",
    overrides = list()
  )
}

# Collapse the setup and the steps into one specification. Later steps of the
# same kind override earlier ones; colours accumulate.
montage_spec <- function(montage) {
  setup <- montage$setup %||% default_setup()
  spec <- list(
    mapping = list(x = setup$x, y = setup$y, levels = setup$levels),
    layout = setup$layout, gap = setup$gap, size = setup$size,
    colors = list(), exposure = default_exposure(), merges = list(), merge_style = list(),
    overlaps = list(),
    crop = NULL, zooms = list(), arrows = list(), blur = NULL, channel_labels = character(), view_labels = character(), scale_bar = NULL, legend = NULL, preview_positions = NULL,
    headers = list(x = TRUE, y = TRUE, size = 7, color = "black")
  )
  for (step in montage$steps) {
    p <- step$params
    if (step$type == "adjust_colors") {
      spec$colors[names(p)] <- p
    } else if (step$type == "adjust_exposure") {
      spec$exposure <- p
    } else if (step$type == "adjust_layout") {
      for (nm in intersect(names(p), c("x", "y", "levels"))) spec$mapping[[nm]] <- p[[nm]]
      if (!is.null(p$layout)) spec$layout <- p$layout
      if (!is.null(p$gap)) spec$gap <- p$gap
    } else if (step$type == "add_merge") {
      spec$merges[[p$name]] <- p$channels
      spec$merge_style[[p$name]] <- list(colors = p$colors)
    } else if (step$type == "add_overlap") {
      # overlaps are expanded like merges, but rendered differently
      spec$merges[[p$name]] <- p$channels
      spec$overlaps[[p$name]] <- list(color = p$color, threshold = p$threshold)
    } else if (step$type == "add_crop") {
      spec$crop <- p
    } else if (step$type == "add_zoom") {
      spec$zooms <- c(spec$zooms, list(p))
    } else if (step$type == "add_blur") {
      spec$blur <- p
    } else if (step$type == "rename_channels") {
      spec$channel_labels[names(p)] <- unlist(p)
    } else if (step$type == "rename_views") {
      spec$view_labels[names(p)] <- unlist(p)
    } else if (step$type == "add_arrows") {
      spec$arrows <- c(spec$arrows, list(p))
    } else if (step$type == "add_scale_bar") {
      spec$scale_bar <- p
    } else if (step$type == "preview_positions") {
      spec$preview_positions <- p
    } else if (step$type == "add_color_legend") {
      spec$legend <- p
    } else if (step$type == "adjust_headers") {
      spec$headers <- p
    } else if (step$type == "adjust_size") {
      spec$size <- p
    }
  }
  check_xy(spec$mapping$x, spec$mapping$y, call = NULL)
  spec <- resolve_marks(spec, montage$data)
  spec
}

# Crop, zooms and arrows of the steps, with their positions from the data. A
# zoom without an angle on an image takes the angle of the montage's crop
# there, or of the data's crop if the montage shows the full images.
resolve_marks <- function(spec, data) {
  regions <- data$regions %||% list()
  if (!is.null(spec$crop)) {
    p <- spec$crop
    spec$crop <- region_view(regions[[p$name]], width = p$width, height = p$height, units = p$units, angle = p$angle)
  }
  crop <- data_crop(data)
  parent <- spec$crop %||% if (!is.null(crop)) region_view(crop)
  n <- length(spec$zooms)
  spec$zooms <- lapply(spec$zooms, function(p) {
    z <- region_view(regions[[p$name]], parent = parent, width = p$width, height = p$height, units = p$units, angle = p$angle)
    z$box <- p$box
    # with several zooms, each is numbered in its box and panels
    z$label <- p$label %||% if (n == 1) NA_character_ else as.character(match(p$name, vapply(spec$zooms, `[[`, "", "name")))
    z
  })
  names(spec$zooms) <- vapply(spec$zooms, `[[`, character(1), "name")
  spec$arrows <- lapply(spec$arrows, function(p) {
    p$at <- data$arrows[[p$name]]$at
    p
  })
  spec
}

# Views: the main view (full image or crop) first, then the zooms.
montage_views <- function(spec) {
  main <- spec$crop %||% list(name = "full", width = NULL)
  main$main <- TRUE
  zooms <- lapply(spec$zooms, function(z) {
    z$main <- FALSE
    z
  })
  views <- c(list(main), unname(zooms))
  names(views) <- vapply(views, `[[`, character(1), "name")
  views
}
