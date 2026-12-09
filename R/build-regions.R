# Crop and zoom regions in source pixels, and the boxes marking zooms.

# Regions ----------------------------------------------------------------------------

# The region of the source image shown in each panel, in 1-based pixels
# (x0, x1, y0, y1), and the panel aspect ratio. No pixels are read.
# Rotated regions also have their exact center (.cx, .cy, in 0-based pixel
# coordinates) and angle; their x0 ... y1 describe the region before rotation
# about its center, which gives its size in pixels.
montage_regions <- function(space, images, views, call = rlang::caller_env()) {
  panels <- space$panels
  first_source <- vapply(panels$.sources, `[`, integer(1), 1)
  nodes <- lapply(vctrs::vec_data(images$img[first_source]), `[[`, "node")
  outside <- list()
  regions <- lapply(seq_len(nrow(panels)), function(i) {
    view <- views[[panels$view[i]]]
    row <- space$data[panels$.row[i], , drop = FALSE]
    r <- view_region(view, row, nodes[[i]], call)
    if (!isTRUE(view$main) && !is.null(views[[1]]$width)) {
      crop <- view_region(views[[1]], row, nodes[[i]], call)
      if (!region_within(r, crop)) {
        where <- basename(row$filepath)
        outside[[view$name]] <<- unique(c(outside[[view$name]], where))
      }
    }
    r
  })
  if (length(outside) > 0) {
    main <- views[[1]]$name
    zoom <- names(outside)[1]
    where <- outside[[1]]
    cli::cli_abort(
      c(
        "The zoom {.val {zoom}} reaches beyond the crop {.val {main}}.",
        "x" = "Affected: {.file {where}}.",
        "i" = "Move it, make it smaller, or make the crop larger."
      ),
      call = call
    )
  }
  m <- do.call(rbind, regions)
  panels$.cx <- vapply(regions, attr, numeric(1), "cx")
  panels$.cy <- vapply(regions, attr, numeric(1), "cy")
  panels$.angle <- vapply(regions, attr, numeric(1), "angle")
  panels$.x0 <- m[, 1]
  panels$.x1 <- m[, 2]
  panels$.y0 <- m[, 3]
  panels$.y1 <- m[, 4]
  panels$.aspect <- (m[, 4] - m[, 3] + 1) / (m[, 2] - m[, 1] + 1)
  # use the requested shape rather than rounded pixel counts
  for (v in names(views)) {
    if (!is.null(views[[v]]$width)) {
      panels$.aspect[panels$view == v] <- views[[v]]$height / views[[v]]$width
    }
  }
  space$panels <- panels
  space
}

view_region <- function(view, row, node, call) {
  sx <- node$size_x
  sy <- node$size_y
  if (is.null(view$width)) {
    return(upright_region(1, sx, 1, sy))
  }
  if (view$units == "um") {
    if (is.na(node$pixel_size)) {
      cli::cli_abort(
        c(
          "{.val {view$name}} is sized in micrometres, but the image {.file {basename(row$filepath)}} has no known pixel size.",
          "i" = "Give the size in pixels, with {.code units = \"px\"}."
        ),
        call = call
      )
    }
    w <- round(view$width / node$pixel_size)
    h <- round(view$height / node$pixel_size)
  } else {
    w <- round(view$width)
    h <- round(view$height)
  }
  center <- lookup_center(view, row, call)
  angle <- view_angle(view, row, call)
  # 0-based pixel coordinates of the full image
  cx <- center[1]
  cy <- center[2]
  what <- paste(view$type %||% "view", encodeString(view$name, quote = "\""))
  beyond <- function(how = "") {
    cli::cli_abort(
      c(
        "The {what}{how} reaches beyond the image {.file {basename(row$filepath)}}.",
        "i" = "Move its center or make it smaller."
      ),
      call = call
    )
  }
  if (angle != 0) {
    # rotated regions: all corners must lie within the image
    x0 <- round(cx - w / 2) + 1
    y0 <- round(cy - h / 2) + 1
    r <- c(x0, x0 + w - 1, y0, y0 + h - 1)
    attr(r, "cx") <- cx
    attr(r, "cy") <- cy
    attr(r, "angle") <- angle
    k <- region_corners(r)
    tol <- 1e-6
    if (any(k$x < -tol | k$x > sx + tol | k$y < -tol | k$y > sy + tol)) {
      beyond(paste0(", rotated by ", format_num(round(angle, 1)), " degrees,"))
    }
    return(r)
  }
  if (w > sx || h > sy) {
    cli::cli_abort(
      "The {what} ({w} x {h} px) is larger than the image {.file {basename(row$filepath)}} ({sx} x {sy} px).",
      call = call
    )
  }
  # whole pixels: a region within half a pixel of the edge is moved inside
  if (cx - w / 2 < -0.5 || cx + w / 2 > sx + 0.5 || cy - h / 2 < -0.5 || cy + h / 2 > sy + 0.5) {
    beyond()
  }
  x0 <- min(max(round(cx - w / 2) + 1, 1), sx - w + 1)
  y0 <- min(max(round(cy - h / 2) + 1, 1), sy - h + 1)
  upright_region(x0, x0 + w - 1, y0, y0 + h - 1)
}

upright_region <- function(x0, x1, y0, y1) {
  r <- c(x0, x1, y0, y1)
  attr(r, "cx") <- (x0 - 1 + x1) / 2
  attr(r, "cy") <- (y0 - 1 + y1) / 2
  attr(r, "angle") <- 0
  r
}

# The angle of a view for an image: its `angle` override, else the angle of
# its position on that image; without one, a zoom takes the crop's (its
# parent's), anything else 0. Degrees, counterclockwise as in ImageJ / Fiji.
view_angle <- function(view, row, call) {
  if (!is.null(view$angle)) {
    a <- view$angle
  } else {
    a <- attr(lookup_center(view, row, call), "angle")
    if (is.null(a) || is.na(a)) {
      a <- if (identical(view$type, "zoom") && !is.null(view$parent)) view_angle(view$parent, row, call) else 0
    }
  }
  a %% 360
}

# Whether region r lies within region `outer` (both may be rotated): all
# corners of r, in the frame of `outer`, fall inside it.
region_within <- function(r, outer, tol = 1e-6) {
  k <- region_corners(r)
  a <- attr(outer, "angle") * pi / 180
  dx <- k$x - attr(outer, "cx")
  dy <- k$y - attr(outer, "cy")
  u <- dx * cos(a) - dy * sin(a)
  v <- dx * sin(a) + dy * cos(a)
  w <- outer[2] - outer[1] + 1
  h <- outer[4] - outer[3] + 1
  all(abs(u) <= w / 2 + tol & abs(v) <= h / 2 + tol)
}

# Corners of a region in 0-based image coordinates: top-left, top-right,
# bottom-right, bottom-left in the region's own frame.
region_corners <- function(r) {
  w <- r[2] - r[1] + 1
  h <- r[4] - r[3] + 1
  u <- c(-1, 1, 1, -1) * w / 2
  v <- c(-1, -1, 1, 1) * h / 2
  image_point(attr(r, "cx"), attr(r, "cy"), attr(r, "angle"), u, v)
}

# A point (u, v) in the frame of a region (x along the region, y down,
# centered) to image coordinates. The region's x axis points along `angle`
# counterclockwise; image y points down.
image_point <- function(cx, cy, angle, u, v) {
  a <- angle * pi / 180
  list(x = cx + u * cos(a) + v * sin(a), y = cy - u * sin(a) + v * cos(a))
}

# Image coordinates (0-based pixels, as in ImageJ) to mm on panel i.
panel_point <- function(panels, i, px, py) {
  a <- panels$.angle[i] * pi / 180
  dx <- px - panels$.cx[i]
  dy <- py - panels$.cy[i]
  u <- dx * cos(a) - dy * sin(a)
  v <- dx * sin(a) + dy * cos(a)
  w <- panels$.x1[i] - panels$.x0[i] + 1
  h <- panels$.y1[i] - panels$.y0[i] + 1
  list(
    x = (panels$xmin[i] + panels$xmax[i]) / 2 + u * (panels$xmax[i] - panels$xmin[i]) / w,
    y = (panels$ymin[i] + panels$ymax[i]) / 2 + v * (panels$ymax[i] - panels$ymin[i]) / h
  )
}

# The center of a view on an image (a row of the panel data), with its angle
# as an attribute. Positions are looked up by file name.
lookup_center <- function(view, row, call) {
  center <- view$center
  hit <- which(center$file == basename(row$filepath))
  if (length(hit) != 1) {
    cli::cli_abort(
      "The data has no position of {.val {view$name}} for {.file {basename(row$filepath)}}.",
      call = call
    )
  }
  angle <- if ("angle" %in% names(center)) center$angle[hit] else NA_real_
  structure(c(center$x[hit], center$y[hit]), angle = angle)
}

panel_where <- function(row) {
  cols <- intersect(c("filepath", "channel"), names(row))
  paste0(cols, " = ", vapply(cols, function(k) as.character(row[[k]]), ""), collapse = ", ")
}

# Boxes marking zoom regions on the main panels, in mm.
montage_boxes <- function(space, panels, images, views, call = rlang::caller_env()) {
  zooms <- Filter(function(v) !isTRUE(v$main), views)
  main <- views[[1]]$name
  boxes <- list()
  for (z in zooms) {
    if (identical(z$box, "none")) next
    on <- panels$view == main & (z$box == "all" | (panels$.is_merge & !panels$.is_overlap))
    for (i in which(on)) {
      row <- space$data[panels$.row[i], , drop = FALSE]
      node <- vctrs::vec_data(images$img[panels$.sources[[i]][1]])[[1]]$node
      zr <- view_region(z, row, node, call)
      k <- region_corners(zr)
      # zooms lie within the main view (checked in montage_regions())
      k <- panel_point(panels, i, k$x, k$y)
      # corners 1-4 (top-left first, in the zoom's own frame) and the extent
      b <- c(
        x1 = k$x[1], x2 = k$x[2], x3 = k$x[3], x4 = k$x[4],
        y1 = k$y[1], y2 = k$y[2], y3 = k$y[3], y4 = k$y[4],
        xmin = min(k$x), xmax = max(k$x), ymin = min(k$y), ymax = max(k$y)
      )
      b <- as.data.frame(as.list(b))
      # boxes contrast with the panel: black on light panels
      b$color <- ink_on(panels$.background[i])
      b$label <- z$label %||% NA_character_
      boxes[[length(boxes) + 1]] <- b
    }
  }
  if (length(boxes) == 0) NULL else do.call(rbind, boxes)
}

# Labels of numbered zooms in the top-left corner of their panels, in mm.
montage_zoom_labels <- function(panels, views) {
  labels <- vapply(views, function(v) v$label %||% NA_character_, character(1))
  labels <- labels[!is.na(labels)]
  on <- which(panels$view %in% names(labels))
  if (length(on) == 0) {
    return(NULL)
  }
  data.frame(
    x = panels$xmin[on],
    y = panels$ymin[on],
    label = unname(labels[panels$view[on]])
  )
}

# Zoom labels: white text, in the size of scale bar labels, on a black
# square in the top-left corner of the box or panel (side in mm).
zoom_label_style <- list(size = 7, color = "white", fill = "black", side = 3)
