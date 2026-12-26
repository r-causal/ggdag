# Property harness for the automatic label geoms.
#
# `label_property_draw()` draws a plot once on an off-screen device and
# returns, per panel, what the label grob worked with and what it drew:
#
# - the engine's view, read from the frame of `makeContent.dag_labels_auto()`
#   at the moment it counts what each placed box still hits: the labels and
#   nodes in millimetres, the panel size, the placement, the per-label counts
#   behind `unresolved`, and the `max.overlaps` allowance;
# - the drawing, read from the forced grob tree: the label boxes, texts, and
#   leader segments in millimetres, and the edge ink the edge layers drew in
#   the same panel.
#
# `label_property_faults()` then measures every label against the drawing
# with geometry written here, independently of the package's own helpers:
# boxes that overlap each other, a node, or the panel border, leaders that
# run through a foreign node or label box, and boxes drawn over edge ink.
# `label_property_check()` turns those into expectations: a label with a
# fault is reported as unresolved (by its row, not its text), the draw that
# leaves one warns once and names it, and every label is either drawn or
# named as left out.

# Whether the slow property cases run: the dense graphs, the device and size
# sweeps, and the fresh-session determinism check.
run_label_property_perf <- function() {
  identical(Sys.getenv("GGDAG_RUN_PERF_TESTS"), "1")
}

skip_unless_label_property_perf <- function() {
  skip_if_not(
    run_label_property_perf(),
    "set GGDAG_RUN_PERF_TESTS=1 to run the slow label property cases"
  )
}

# Whether the dense graphs of 200 and 1000 nodes run. The work budget stops
# their placement, but they still take far longer than the other slow cases.
skip_unless_heavy_label_tests <- function() {
  skip_if_not(
    identical(Sys.getenv("GGDAG_RUN_HEAVY_LABEL_TESTS"), "1"),
    "set GGDAG_RUN_HEAVY_LABEL_TESTS=1 to run the 200- and 1000-node label cases"
  )
}

# Generators -----------------------------------------------------------------

label_property_words <- c(
  "Age",
  "Sex",
  "Income",
  "Education",
  "Smoking",
  "Alcohol",
  "Diet",
  "Exercise",
  "Sleep",
  "Stress",
  "Blood pressure",
  "Cholesterol",
  "Body mass index",
  "Medication",
  "Genetics",
  "Neighbourhood",
  "Air pollution",
  "Social support",
  "Depression",
  "Outcome",
  "Exposure",
  "Insurance",
  "Occupation",
  "Inflammation"
)

# A random DAG of `n` nodes drawn from `seed`: the nodes are put in a random
# order and each later node takes an edge from each earlier one with
# probability `p`, so some nodes may be isolated. Labels are one or two
# words from `label_property_words`, with `style` making them longer
# ("long"), breaking them over lines ("multiline"), or mixing every kind with
# empty, missing, and white-space labels ("mixed"). The DAG is drawn from its
# own RNG stream, so the caller's stream is untouched.
random_label_dag <- function(
  seed,
  n,
  p = 0.2,
  style = c("short", "long", "multiline", "mixed")
) {
  style <- match.arg(style)
  withr::with_seed(seed, {
    names <- paste0("v", seq_len(n))
    order <- sample(names)
    edges <- character()
    for (j in seq_len(n)[-1]) {
      parents <- order[seq_len(j - 1)][stats::runif(j - 1) < p]
      edges <- c(edges, sprintf("%s -> %s", parents, order[[j]]))
    }
    words <- function(k) {
      paste(sample(label_property_words, k), collapse = " ")
    }
    labels <- vapply(
      seq_len(n),
      function(i) {
        kind <- switch(
          style,
          short = "short",
          long = "long",
          multiline = "multiline",
          mixed = sample(
            c("short", "long", "multiline", "empty", "na", "blank"),
            1,
            prob = c(0.45, 0.2, 0.2, 0.05, 0.05, 0.05)
          )
        )
        switch(
          kind,
          short = words(1),
          long = words(3),
          multiline = paste(words(1), words(1), sep = "\n"),
          empty = "",
          na = NA_character_,
          blank = " "
        )
      },
      character(1)
    )
  })
  dag <- dagitty::dagitty(paste0(
    "dag {\n",
    paste(c(names, edges), collapse = "\n"),
    "\n}"
  ))
  names(labels) <- names
  label(dag) <- labels
  dag
}

# The label text a node should carry on the page: `NA` for a node whose
# label is missing, empty, or only white space.
label_property_expected <- function(labels) {
  blank <- is.na(labels) | !nzchar(trimws(gsub("\u00a0", " ", labels)))
  labels[blank] <- NA_character_
  labels
}

# Drawing --------------------------------------------------------------------

# Open an off-screen device of `size` inches. `ragg` and `png` are raster
# devices at `res` dots per inch (`png` is the grDevices device of the
# platform, Quartz on macOS); `svglite` and `pdf` are vector devices. The
# device is closed, unless the caller has closed it, and the file removed
# when `env` exits. Returns the file.
open_label_property_device <- function(
  device,
  size,
  res = 150,
  env = parent.frame()
) {
  if (identical(device, "ragg")) {
    testthat::skip_if_not_installed("ragg")
  }
  if (identical(device, "svglite")) {
    testthat::skip_if_not_installed("vdiffr")
  }
  ext <- switch(device, ragg = , png = ".png", svglite = ".svg", pdf = ".pdf")
  file <- tempfile(fileext = ext)
  switch(
    device,
    ragg = ragg::agg_png(
      file,
      width = size[[1]],
      height = size[[2]],
      units = "in",
      res = res
    ),
    png = grDevices::png(
      file,
      width = size[[1]],
      height = size[[2]],
      units = "in",
      res = res
    ),
    # the svglite device vdiffr bundles, which writes the same SVG
    svglite = utils::getFromNamespace("svglite", "vdiffr")(
      file,
      width = size[[1]],
      height = size[[2]]
    ),
    pdf = grDevices::pdf(file, width = size[[1]], height = size[[2]])
  )
  device_number <- grDevices::dev.cur()
  # a caller may close the device itself to have the file written
  withr::defer(
    {
      if (device_number %in% grDevices::dev.list()) {
        grDevices::dev.off(device_number)
      }
      unlink(file)
    },
    envir = env
  )
  # see `reset_engine_metric_cache()`
  reset_engine_metric_cache()
  invisible(file)
}

# Record the engine's view of each panel while `code` runs. The tracer runs
# inside `label_box_overlap_counts()` and reads the frame of the
# `makeContent.dag_labels_auto()` call that asked for the counts; it reaches
# the store through an option.
with_label_property_trace <- function(code) {
  store <- new.env(parent = emptyenv())
  store$panels <- list()
  withr::local_options(ggdag_label_property_capture = store)
  suppressMessages(trace(
    "label_box_overlap_counts",
    where = asNamespace("ggdag"),
    exit = quote({
      store <- getOption("ggdag_label_property_capture")
      if (!is.null(store) && !is.null(leaders)) {
        frames <- Filter(
          function(env) {
            exists("drawn_text", envir = env, inherits = FALSE) &&
              exists("panel_width", envir = env, inherits = FALSE)
          },
          sys.frames()
        )
        frame <- frames[[length(frames)]]
        store$panels[[length(store$panels) + 1]] <- list(
          name = frame$x$name,
          width = frame$panel_width,
          height = frame$panel_height,
          text = as.character(frame$labels$label),
          drawn_text = as.character(frame$drawn_text),
          gp = lapply(seq_len(nrow(frame$labels)), frame$label_gp),
          padding = c(frame$pad_w, frame$pad_h),
          labels = frame$label_input,
          nodes = frame$node_input,
          edges = frame$edge_input,
          bounds = frame$bounds,
          placed = frame$placed,
          leader = frame$par$min.segment.length,
          boxed = isTRUE(frame$par$boxed),
          max_overlaps = frame$par$max.overlaps %||% Inf,
          counts = returnValue()
        )
      }
    }),
    print = FALSE
  ))
  withr::defer(
    suppressMessages(untrace(
      "label_box_overlap_counts",
      where = asNamespace("ggdag")
    ))
  )
  value <- code
  list(value = value, panels = store$panels)
}

# Force `gtable` on the current device, recording the engine's view of every
# label panel and the unresolved-label warnings the draw signals. Other
# warnings are left to the caller.
force_label_property <- function(gtable) {
  warnings <- list()
  traced <- with_label_property_trace({
    grid::grid.newpage()
    withCallingHandlers(
      grid::forceGrob(gtable),
      ggdag_label_unresolved_warning = function(cnd) {
        # jarl-ignore undesirable_operator: the handler records into the local state
        warnings[[length(warnings) + 1]] <<- cnd
        rlang::cnd_muffle(cnd)
      }
    )
  })
  forced <- traced$value
  panels <- lapply(traced$panels, function(panel) {
    tree <- grid::getGrob(forced, panel$name, global = FALSE)
    panel_grob <- label_property_panel_grob(forced, panel$name)
    panel$drawn <- label_property_drawn(tree, panel)
    panel$ink <- label_property_edge_ink(panel_grob, panel)
    panel$shapes <- label_property_node_shapes(panel_grob, panel)
    panel
  })
  list(panels = panels, warnings = warnings, forced = forced)
}

# Build `plot`, draw it on a fresh device of `size` inches, and force it.
label_property_draw <- function(
  plot,
  size = c(7, 5),
  res = 150,
  device = "ragg"
) {
  open_label_property_device(device, size, res)
  gtable <- ggplot2::ggplot_gtable(ggplot2::ggplot_build(plot))
  force_label_property(gtable)
}

# The panel gTree of the forced gtable that holds the label tree `name`.
label_property_panel_grob <- function(forced, name) {
  for (child in forced$children) {
    if (!grepl("^panel", child$name %||% "")) {
      next
    }
    found <- grid::getGrob(child, name, global = FALSE)
    if (!is.null(found)) {
      return(child)
    }
  }
  NULL
}

# What one forced label tree drew, in millimetres: the box and text of every
# label that was drawn, by its row in the engine's input, and the leader
# segments in the order they were drawn.
label_property_drawn <- function(tree, panel) {
  children <- tree$children
  names <- vapply(children, function(child) child$name %||% "", character(1))
  boxes <- unname(children[grepl("roundrect", names)])
  texts <- unname(children[grepl("text", names)])
  segments <- unname(children[grepl("segments", names)])
  n_drawn <- length(texts)

  text_table <- data.frame(
    label = vapply(texts, function(t) as.character(t$label), character(1)),
    x = vapply(texts, function(t) grid::convertX(t$x, "mm", TRUE), numeric(1)),
    y = vapply(texts, function(t) grid::convertY(t$y, "mm", TRUE), numeric(1)),
    width = vapply(
      texts,
      function(t) grid::convertWidth(grid::grobWidth(t), "mm", TRUE),
      numeric(1)
    ),
    height = vapply(
      texts,
      function(t) grid::convertHeight(grid::grobHeight(t), "mm", TRUE),
      numeric(1)
    ),
    stringsAsFactors = FALSE
  )
  box_table <- do.call(
    rbind,
    c(
      list(data.frame(
        x = numeric(),
        y = numeric(),
        w = numeric(),
        h = numeric()
      )),
      lapply(boxes, function(box) {
        data.frame(
          x = grid::convertX(box$vp$x, "mm", TRUE),
          y = grid::convertY(box$vp$y, "mm", TRUE),
          w = grid::convertWidth(box$vp$width, "mm", TRUE),
          h = grid::convertHeight(box$vp$height, "mm", TRUE)
        )
      })
    )
  )
  leaders <- do.call(
    rbind,
    c(
      list(data.frame(
        x0 = numeric(),
        y0 = numeric(),
        x1 = numeric(),
        y1 = numeric()
      )),
      lapply(segments, function(s) {
        data.frame(
          x0 = grid::convertX(s$x0, "mm", TRUE),
          y0 = grid::convertY(s$y0, "mm", TRUE),
          x1 = grid::convertX(s$x1, "mm", TRUE),
          y1 = grid::convertY(s$y1, "mm", TRUE)
        )
      })
    )
  )
  list(
    texts = text_table,
    boxes = box_table,
    leaders = leaders,
    n_children = length(children),
    n_drawn = n_drawn
  )
}

# Convert a unit vector of a grob drawn in the panel to millimetres, given the
# panel's size: the panel draws in npc, and in native units that span the
# same 0 to 1 range.
label_property_mm <- function(u, extent) {
  type <- unique(grid::unitType(u))
  if (identical(type, "mm")) {
    return(as.numeric(u))
  }
  if (all(type %in% c("npc", "native"))) {
    return(as.numeric(u) * extent)
  }
  rlang::abort(paste("unexpected unit", paste(type, collapse = ", ")))
}

# The edge centrelines drawn in one forced panel, in millimetres, one data
# frame per drawn path: the ggarrow engine's `arrow_path` (built in
# millimetres) and the polylines of the ggraph engine's capped paths. Arcs
# drawn by `curve_arrow` are resolved by grid from the viewport and are not
# read here.
label_property_edge_ink <- function(panel_grob, panel) {
  if (is.null(panel_grob)) {
    return(list())
  }
  paths <- list()
  visit <- function(grob) {
    if (inherits(grob, "arrow_path")) {
      ids <- grob$id_rle
      ids <- if (inherits(ids, "rle")) {
        inverse.rle(ids)
      } else {
        fields <- unclass(ids)
        rep(fields$group, fields$length)
      }
      points <- data.frame(
        x = label_property_mm(grob$x, panel$width),
        y = label_property_mm(grob$y, panel$height)
      )
      # jarl-ignore undesirable_operator: the visitor collects into the enclosing list
      paths <<- c(paths, unname(split(points, factor(ids, unique(ids)))))
      return(invisible())
    }
    if (inherits(grob, "polyline") && !grepl("^panel\\.grid", grob$name)) {
      ids <- grob$id %||% rep(1L, length(grob$x))
      if (!is.null(grob$id.lengths)) {
        ids <- rep(seq_along(grob$id.lengths), grob$id.lengths)
      }
      points <- data.frame(
        x = label_property_mm(grob$x, panel$width),
        y = label_property_mm(grob$y, panel$height)
      )
      # jarl-ignore undesirable_operator: the visitor collects into the enclosing list
      paths <<- c(paths, unname(split(points, factor(ids, unique(ids)))))
      return(invisible())
    }
    if (inherits(grob, "dag_labels_auto")) {
      return(invisible())
    }
    for (child in grob$children) {
      visit(child)
    }
  }
  visit(panel_grob)
  lapply(paths, label_property_densify)
}

# The node shapes one forced panel drew, in millimetres, read from the point
# grobs of its node layers: one row per drawn node position with its centre,
# whether it is drawn as a square, and its radius (a disc) or half side (a
# square). R draws a solid circle (`pch` 19, 16, 21) of radius 0.375 times
# the font size in big points, stroked by half its line width, and a solid
# square (`pch` 15, 22) of half side that radius times sqrt(pi) / 2; a node
# drawn by several layers, as a shadowed path plot draws it, takes the
# largest. A panel whose nodes are not drawn as points falls back to the
# shapes the engine was given, marked by the `source` attribute.
label_property_node_shapes <- function(panel_grob, panel) {
  rows <- list()
  visit <- function(grob) {
    if (inherits(grob, "points") && length(grob$x) > 0) {
      n <- length(grob$x)
      pch <- rep_len(grob$pch, n)
      fontsize <- rep_len(grob$gp$fontsize %||% 12, n)
      lwd <- rep_len(grob$gp$lwd %||% 1, n)
      radius <- 0.375 * fontsize * 25.4 / 72
      square <- pch %in% c(0, 15, 22)
      stroke <- ifelse(pch %in% c(0, 15), 0, lwd * 25.4 / 96 / 2)
      size <- ifelse(square, radius * sqrt(pi) / 2, radius) + stroke
      # jarl-ignore undesirable_operator: the visitor collects into the enclosing list
      rows[[length(rows) + 1]] <<- data.frame(
        x = label_property_mm(grob$x, panel$width),
        y = label_property_mm(grob$y, panel$height),
        radius = size,
        outline = ifelse(square, size, NA_real_),
        square = square
      )
      return(invisible())
    }
    if (inherits(grob, "dag_labels_auto")) {
      return(invisible())
    }
    for (child in grob$children) {
      visit(child)
    }
  }
  if (!is.null(panel_grob)) {
    visit(panel_grob)
  }
  if (length(rows) == 0) {
    shapes <- panel$nodes[, c("x", "y", "radius", "outline", "square")]
    attr(shapes, "source") <- "engine"
    return(shapes)
  }
  shapes <- do.call(rbind, rows)
  key <- paste(signif(shapes$x, 9), signif(shapes$y, 9))
  largest_first <- order(key, -shapes$radius)
  shapes <- shapes[largest_first, ]
  shapes <- shapes[!duplicated(key[largest_first]), ]
  rownames(shapes) <- NULL
  attr(shapes, "source") <- "drawn"
  shapes
}

# A polyline resampled every `spacing` millimetres.
label_property_densify <- function(path, spacing = 0.25) {
  if (nrow(path) < 2) {
    return(path)
  }
  pieces <- lapply(seq_len(nrow(path) - 1), function(i) {
    dx <- path$x[[i + 1]] - path$x[[i]]
    dy <- path$y[[i + 1]] - path$y[[i]]
    steps <- max(1, ceiling(sqrt(dx^2 + dy^2) / spacing))
    f <- seq(0, 1, length.out = steps + 1)[-(steps + 1)]
    data.frame(x = path$x[[i]] + f * dx, y = path$y[[i]] + f * dy)
  })
  rbind(do.call(rbind, pieces), path[nrow(path), c("x", "y")])
}

# Geometry ---------------------------------------------------------------------

# Overlap tolerance in millimetres: two shapes that only touch, or overlap by
# less than floating-point dust, do not count.
label_property_tol <- 1e-6

prop_segment_point_dist <- function(px, py, x0, y0, x1, y1) {
  dx <- x1 - x0
  dy <- y1 - y0
  l2 <- dx^2 + dy^2
  t <- if (l2 == 0) {
    0
  } else {
    pmax(0, pmin(1, ((px - x0) * dx + (py - y0) * dy) / l2))
  }
  sqrt((px - x0 - t * dx)^2 + (py - y0 - t * dy)^2)
}

prop_rect_point_dist <- function(xmin, ymin, xmax, ymax, px, py) {
  dx <- pmax(xmin - px, 0, px - xmax)
  dy <- pmax(ymin - py, 0, py - ymax)
  sqrt(dx^2 + dy^2)
}

# Whether the segment passes through the inside of the rectangle shrunk by
# the tolerance, by Liang-Barsky clipping.
prop_segment_enters_rect <- function(x0, y0, x1, y1, xmin, ymin, xmax, ymax) {
  xmin <- xmin + label_property_tol
  ymin <- ymin + label_property_tol
  xmax <- xmax - label_property_tol
  ymax <- ymax - label_property_tol
  if (xmin >= xmax || ymin >= ymax) {
    return(FALSE)
  }
  dx <- x1 - x0
  dy <- y1 - y0
  enter <- 0
  exit <- 1
  p <- c(-dx, dx, -dy, dy)
  q <- c(x0 - xmin, xmax - x0, y0 - ymin, ymax - y0)
  for (k in 1:4) {
    if (p[[k]] == 0) {
      if (q[[k]] < 0) {
        return(FALSE)
      }
    } else if (p[[k]] < 0) {
      enter <- max(enter, q[[k]] / p[[k]])
    } else {
      exit <- min(exit, q[[k]] / p[[k]])
    }
  }
  exit - enter > 0
}

# The half side of the square node `j` is drawn as.
prop_square_half <- function(nodes, j) {
  outline <- nodes$outline[[j]] %||% NA_real_
  if (is.finite(outline)) outline else nodes$radius[[j]]
}

prop_is_square <- function(nodes, j) {
  isTRUE(nodes$square[[j]] %in% TRUE)
}

# Whether the rectangle overlaps node `j`, as the disc or the square it is
# drawn as.
prop_rect_hits_node <- function(xmin, ymin, xmax, ymax, nodes, j) {
  if (prop_is_square(nodes, j)) {
    half <- prop_square_half(nodes, j)
    ox <- min(xmax, nodes$x[[j]] + half) - max(xmin, nodes$x[[j]] - half)
    oy <- min(ymax, nodes$y[[j]] + half) - max(ymin, nodes$y[[j]] - half)
    return(ox > label_property_tol && oy > label_property_tol)
  }
  prop_rect_point_dist(xmin, ymin, xmax, ymax, nodes$x[[j]], nodes$y[[j]]) <
    nodes$radius[[j]] - label_property_tol
}

# Whether the segment passes through node `j`, as the disc or the square.
prop_segment_hits_node <- function(x0, y0, x1, y1, nodes, j) {
  if (prop_is_square(nodes, j)) {
    half <- prop_square_half(nodes, j)
    return(prop_segment_enters_rect(
      x0,
      y0,
      x1,
      y1,
      nodes$x[[j]] - half,
      nodes$y[[j]] - half,
      nodes$x[[j]] + half,
      nodes$y[[j]] + half
    ))
  }
  prop_segment_point_dist(nodes$x[[j]], nodes$y[[j]], x0, y0, x1, y1) <
    nodes$radius[[j]] - label_property_tol
}

# Faults -----------------------------------------------------------------------

# The box of every label in one panel as the engine placed it, in millimetres.
label_property_boxes <- function(panel) {
  data.frame(
    xmin = panel$placed$x - panel$labels$width / 2,
    ymin = panel$placed$y - panel$labels$height / 2,
    xmax = panel$placed$x + panel$labels$width / 2,
    ymax = panel$placed$y + panel$labels$height / 2
  )
}

# The leader the documented rule draws for each label: from the edge of the
# label's node disc toward the nearest point of its box, when that point is
# more than the leader threshold beyond the disc. The node is the one whose
# centre is nearest the label's. One row per label, `NA` for none.
label_property_leaders <- function(panel) {
  labels <- panel$labels
  nodes <- panel$nodes
  boxes <- label_property_boxes(panel)
  n <- nrow(labels)
  out <- data.frame(
    x0 = rep(NA_real_, n),
    y0 = rep(NA_real_, n),
    x1 = rep(NA_real_, n),
    y1 = rep(NA_real_, n),
    node = rep(NA_integer_, n)
  )
  for (i in seq_len(n)) {
    if (nrow(nodes) == 0) {
      next
    }
    own <- which.min((nodes$x - labels$x[[i]])^2 + (nodes$y - labels$y[[i]])^2)
    out$node[[i]] <- own
    radius <- nodes$radius[[own]]
    near_x <- min(max(labels$x[[i]], boxes$xmin[[i]]), boxes$xmax[[i]])
    near_y <- min(max(labels$y[[i]], boxes$ymin[[i]]), boxes$ymax[[i]])
    length <- sqrt((near_x - labels$x[[i]])^2 + (near_y - labels$y[[i]])^2)
    if (length - radius <= panel$leader || length <= radius) {
      next
    }
    out$x0[[i]] <- labels$x[[i]] + radius * (near_x - labels$x[[i]]) / length
    out$y0[[i]] <- labels$y[[i]] + radius * (near_y - labels$y[[i]]) / length
    out$x1[[i]] <- near_x
    out$y1[[i]] <- near_y
  }
  out
}

# One row per label of one panel, with a column per kind of fault, each
# measured against the drawing, with the nodes as the drawn point grobs show
# them (see `label_property_node_shapes()`):
# - `box_box`: its box overlaps another label's box;
# - `box_node`: its box overlaps a node, the label's own included;
# - `outside`: its box spills the panel;
# - `leader_node`: its leader runs through a node other than its own;
# - `leader_box`: its leader runs through another label's box;
# - `box_ink`: a drawn edge centreline passes inside its box.
# A label left out under `max.overlaps` is not drawn and cannot fault
# against the others, but its own faults are still measured.
label_property_faults <- function(panel) {
  boxes <- label_property_boxes(panel)
  nodes <- panel$shapes %||% panel$nodes
  leaders <- label_property_leaders(panel)
  # the node a leader starts from, among the drawn shapes
  own <- vapply(
    seq_len(nrow(boxes)),
    function(i) {
      if (nrow(nodes) == 0) {
        return(NA_integer_)
      }
      which.min(
        (nodes$x - panel$labels$x[[i]])^2 + (nodes$y - panel$labels$y[[i]])^2
      )
    },
    integer(1)
  )
  n <- nrow(boxes)
  drawn <- !label_property_dropped(panel)
  out <- data.frame(
    label = seq_len(n),
    text = panel$text,
    box_box = logical(n),
    box_node = logical(n),
    outside = logical(n),
    leader_node = logical(n),
    leader_box = logical(n),
    box_ink = logical(n)
  )
  tol <- label_property_tol
  for (i in seq_len(n)) {
    b <- boxes[i, ]
    others <- setdiff(which(drawn), i)
    for (k in others) {
      ox <- min(b$xmax, boxes$xmax[[k]]) - max(b$xmin, boxes$xmin[[k]])
      oy <- min(b$ymax, boxes$ymax[[k]]) - max(b$ymin, boxes$ymin[[k]])
      if (ox > tol && oy > tol) {
        out$box_box[[i]] <- TRUE
      }
    }
    for (j in seq_len(nrow(nodes))) {
      if (prop_rect_hits_node(b$xmin, b$ymin, b$xmax, b$ymax, nodes, j)) {
        out$box_node[[i]] <- TRUE
      }
    }
    out$outside[[i]] <- b$xmin < -tol ||
      b$ymin < -tol ||
      b$xmax > panel$width + tol ||
      b$ymax > panel$height + tol
    l <- leaders[i, ]
    if (!is.na(l$x0)) {
      for (j in setdiff(seq_len(nrow(nodes)), own[[i]])) {
        if (prop_segment_hits_node(l$x0, l$y0, l$x1, l$y1, nodes, j)) {
          out$leader_node[[i]] <- TRUE
        }
      }
      for (k in others) {
        if (
          prop_segment_enters_rect(
            l$x0,
            l$y0,
            l$x1,
            l$y1,
            boxes$xmin[[k]],
            boxes$ymin[[k]],
            boxes$xmax[[k]],
            boxes$ymax[[k]]
          )
        ) {
          out$leader_box[[i]] <- TRUE
        }
      }
    }
    for (path in panel$ink) {
      inside <- path$x > b$xmin + tol &
        path$x < b$xmax - tol &
        path$y > b$ymin + tol &
        path$y < b$ymax - tol
      if (any(inside)) {
        out$box_ink[[i]] <- TRUE
      }
    }
  }
  out$any <- out$box_box |
    out$box_node |
    out$outside |
    out$leader_node |
    out$leader_box |
    out$box_ink
  out
}

# Which labels of a panel the allowance leaves out.
label_property_dropped <- function(panel) {
  panel$counts > panel$max_overlaps
}

# Checks -----------------------------------------------------------------------

# The labels of one panel with a fault that the grob does not report, by row.
label_property_unreported <- function(
  panel,
  faults = label_property_faults(panel)
) {
  which(faults$any & panel$counts <= 0)
}

# Every property one drawn plot breaks, as a character vector naming each
# problem (empty when the plot keeps them all). `expected` is the label text
# the plot should draw, one element per labelled node over every panel, with
# `NA` for a node whose label is blank; or a list of such vectors, one per
# panel in the order the panels are drawn; or `NULL`, which skips the
# comparison. `warned_before` says the grobs have warned on an earlier draw.
label_property_issues <- function(
  drawn,
  expected = NULL,
  warned_before = FALSE
) {
  issues <- character()
  note <- function(...) {
    # jarl-ignore undesirable_operator: the collector appends to the enclosing vector
    issues <<- c(issues, paste0(...))
  }
  same <- function(a, b) {
    isTRUE(all.equal(a, b, tolerance = 1e-9, check.attributes = FALSE))
  }
  panels <- drawn$panels
  if (length(panels) == 0) {
    note("no label panel was drawn")
  }
  reported <- character()
  dropped <- character()
  for (k in seq_along(panels)) {
    panel <- panels[[k]]
    where <- sprintf("panel %d: ", k)
    faults <- label_property_faults(panel)
    unreported <- label_property_unreported(panel, faults)
    if (length(unreported) > 0) {
      note(
        where,
        "faults left unreported: ",
        label_property_describe(faults[unreported, , drop = FALSE])
      )
    }

    # every label the allowance keeps is drawn, at the box the engine placed
    # it in, and the drawn leaders are the ones the documented rule gives
    drop <- label_property_dropped(panel)
    if (!identical(panel$drawn$texts$label, panel$drawn_text[!drop])) {
      note(where, "the drawn texts are not the labels the allowance keeps")
    } else {
      boxes <- label_property_boxes(panel)[!drop, , drop = FALSE]
      centre_x <- (boxes$xmin + boxes$xmax) / 2
      centre_y <- (boxes$ymin + boxes$ymax) / 2
      if (
        !same(panel$drawn$texts$x, centre_x) ||
          !same(panel$drawn$texts$y, centre_y)
      ) {
        note(where, "a text is not drawn at the centre of its placed box")
      }
      if (
        panel$boxed &&
          (!same(panel$drawn$boxes$x, centre_x) ||
            !same(panel$drawn$boxes$y, centre_y) ||
            !same(panel$drawn$boxes$w, boxes$xmax - boxes$xmin) ||
            !same(panel$drawn$boxes$h, boxes$ymax - boxes$ymin))
      ) {
        note(where, "a drawn box is not the box the engine placed")
      }
    }
    leaders <- label_property_leaders(panel)[!drop, , drop = FALSE]
    leaders <- leaders[!is.na(leaders$x0), c("x0", "y0", "x1", "y1")]
    if (
      nrow(leaders) != nrow(panel$drawn$leaders) ||
        !same(as.matrix(panel$drawn$leaders), as.matrix(leaders))
    ) {
      note(where, "the drawn leaders are not the ones the rule gives")
    }

    # the engine's model of every node covers the node as drawn, to within
    # the clearance it keeps from every node
    shapes <- panel$shapes
    if (identical(attr(shapes, "source"), "drawn") && nrow(panel$nodes) > 0) {
      for (j in seq_len(nrow(panel$nodes))) {
        d <- sqrt(
          (shapes$x - panel$nodes$x[[j]])^2 + (shapes$y - panel$nodes$y[[j]])^2
        )
        nearest <- which.min(d)
        model <- if (isTRUE(panel$nodes$square[[j]] %in% TRUE)) {
          prop_square_half(panel$nodes, j)
        } else {
          panel$nodes$radius[[j]]
        }
        if (length(nearest) == 0 || d[[nearest]] > 1e-6) {
          note(where, "node ", j, " the engine was given is not drawn")
        } else if (shapes$radius[[nearest]] > model + label_node_clearance) {
          note(where, "node ", j, " is drawn larger than the engine models it")
        }
      }
    }

    if (
      is.list(expected) &&
        !identical(sort(panel$text), sort(stats::na.omit(expected[[k]])))
    ) {
      note(where, "the grob was not given every non-blank label of its panel")
    }

    reported <- c(reported, panel$text[panel$counts > 0])
    dropped <- c(dropped, panel$text[drop])
  }
  if (is.list(expected) && length(expected) != length(panels)) {
    note(
      length(panels),
      " label panels drawn where ",
      length(expected),
      " were expected"
    )
  }

  # a draw that leaves anything unresolved warns once and names it; a draw
  # that resolves everything says nothing, and so does a redraw of grobs
  # that have warned already
  if (length(reported) == 0 || warned_before) {
    if (length(drawn$warnings) > 0) {
      note("the draw warns with nothing to report")
    }
  } else if (length(drawn$warnings) != 1) {
    note(
      "the draw leaves ",
      length(unique(reported)),
      " labels unresolved and warns ",
      length(drawn$warnings),
      " times"
    )
  } else {
    # the warning quotes each label it names
    message <- gsub("\\s+", " ", conditionMessage(drawn$warnings[[1]]))
    for (text in unique(gsub("\\s+", " ", reported))) {
      if (!grepl(paste0("\"", text, "\""), message, fixed = TRUE)) {
        note("the warning does not name ", encodeString(text, quote = "\""))
      }
    }
    if (length(dropped) > 0 && !grepl("left out", message, fixed = TRUE)) {
      note("the warning does not say labels were left out")
    }
  }

  if (is.character(expected)) {
    seen <- unlist(lapply(panels, `[[`, "text"))
    if (!identical(sort(seen), sort(expected[!is.na(expected)]))) {
      note("the grobs were not given every non-blank label")
    }
  }
  issues
}

# Expect that one drawn plot keeps every property, naming the plot in the
# failure.
expect_label_properties <- function(
  drawn,
  name,
  expected = NULL,
  warned_before = FALSE
) {
  testthat::expect_identical(
    label_property_issues(drawn, expected, warned_before),
    character(),
    label = paste(name, "property violations")
  )
  invisible(drawn)
}

label_property_describe <- function(faults) {
  if (nrow(faults) == 0) {
    return("none")
  }
  kinds <- c(
    "box_box",
    "box_node",
    "outside",
    "leader_node",
    "leader_box",
    "box_ink"
  )
  paste(
    vapply(
      seq_len(nrow(faults)),
      function(r) {
        sprintf(
          "%d %s (%s)",
          faults$label[[r]],
          encodeString(faults$text[[r]], quote = "\""),
          paste(kinds[unlist(faults[r, kinds])], collapse = ", ")
        )
      },
      character(1)
    ),
    collapse = "; "
  )
}

# The placement of every panel of a draw, for comparing draws: the label,
# its box centre, and the drawn leaders, panel by panel.
label_property_placement <- function(drawn) {
  lapply(drawn$panels, function(panel) {
    list(
      text = panel$text,
      placed = panel$placed,
      counts = panel$counts,
      drawn = panel$drawn[c("texts", "boxes", "leaders")]
    )
  })
}
