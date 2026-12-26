# Correctness of the automatic label geoms where the drawing meets what the
# placement engine was told: leader lines that run through another node or
# under another label, square nodes, the checks on the constructors'
# arguments, label text that is not character, panels with no room at all,
# and labels that are only white space.
#
# The drawn scenes are rendered on an off-screen ragg device at 150 dpi, and
# the geometry each panel was placed in is read from the engine itself:
# `traced_label_draw()` records every call of `place_dag_labels()` one draw
# makes, with the millimetre inputs and the placement it returned. The
# crossings are then measured here, independently of the package's own
# geometry helpers.

no_edges <- data.frame(edge_id = character(), x = numeric(), y = numeric())

# Every call of `place_dag_labels()` one draw of `plot` makes, with its result
# and the rows of the labels the `dag_labels_auto` tree that made the call
# reports as unresolved, and the unresolved-label warnings that draw signals.
# The tracers run inside the package's frames, so they reach the store
# through an option.
#
# A tree reports a label as unresolved when the count of what its box and
# leader still hit, which `label_box_overlap_counts()` returns once per tree
# after placement, is positive. The tree itself names the unresolved labels
# by their text, which two labels can share, so the rows are read from that
# count instead.
#
# The plot is drawn by forcing its gtable, which runs every `makeContent()`
# method once, as a print does, and leaves the forced trees to read. Each tree
# calls the engine once, and counts once, in the order the trees are found in.
traced_label_draw <- function(plot, size) {
  store <- new.env(parent = emptyenv())
  store$calls <- list()
  store$counts <- list()
  withr::local_options(ggdag_label_correctness_capture = store)
  suppressMessages(trace(
    "place_dag_labels",
    where = asNamespace("ggdag"),
    exit = quote({
      store <- getOption("ggdag_label_correctness_capture")
      store$calls[[length(store$calls) + 1]] <- list(
        labels = labels,
        nodes = nodes,
        edges = edges,
        bounds = bounds,
        leader = leader,
        placed = returnValue()
      )
    }),
    print = FALSE
  ))
  withr::defer(
    suppressMessages(untrace("place_dag_labels", where = asNamespace("ggdag")))
  )
  # the tree counts with the leaders it draws; nothing else in a draw does
  suppressMessages(trace(
    "label_box_overlap_counts",
    where = asNamespace("ggdag"),
    exit = quote({
      if (!is.null(leaders)) {
        store <- getOption("ggdag_label_correctness_capture")
        store$counts[[length(store$counts) + 1]] <- returnValue()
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

  file <- tempfile(fileext = ".png")
  open_test_ragg(file, size[[1]], size[[2]], res = 150)
  withr::defer({
    grDevices::dev.off()
    unlink(file)
  })

  warnings <- list()
  gtable <- ggplot2::ggplot_gtable(ggplot2::ggplot_build(plot))
  grid::grid.newpage()
  forced <- withCallingHandlers(
    grid::forceGrob(gtable),
    ggdag_label_unresolved_warning = function(cnd) {
      # jarl-ignore undesirable_operator: the handler records into the local state
      warnings[[length(warnings) + 1]] <<- cnd
      rlang::cnd_muffle(cnd)
    }
  )
  trees <- grid::getGrob(forced, "dag_labels_auto", grep = TRUE, global = TRUE)
  if (inherits(trees, "grob")) {
    trees <- list(trees)
  }
  stopifnot(
    length(trees) == length(store$calls),
    length(trees) == length(store$counts)
  )
  calls <- Map(
    function(call, tree, counts) {
      call$text <- as.character(tree$labels$label)
      call$reported <- which(counts > 0)
      # the tree names exactly the labels of those rows
      stopifnot(identical(
        as.character(tree$unresolved),
        call$text[call$reported]
      ))
      call
    },
    store$calls,
    trees,
    store$counts
  )
  list(calls = calls, warnings = warnings)
}

# The rows of one engine call's labels that `flagged` marks, which the tree
# that made the call does not report as unresolved.
unreported_labels <- function(call, flagged) {
  setdiff(flagged, call$reported)
}

# The rows of one engine call's labels whose box hits nothing, so that only
# their leaders can make them unresolved.
clear_boxes <- function(call) {
  boxes <- data.frame(
    xmin = call$placed$x - call$labels$width / 2,
    ymin = call$placed$y - call$labels$height / 2,
    xmax = call$placed$x + call$labels$width / 2,
    ymax = call$placed$y + call$labels$height / 2
  )
  which(
    label_box_overlap_counts(boxes, call$nodes, call$edges, call$bounds) == 0
  )
}

# Distance from each point to the segment from (x0, y0) to (x1, y1).
point_segment_distance <- function(px, py, x0, y0, x1, y1) {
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

# Whether the segment from (x0, y0) to (x1, y1) passes through the inside of
# the rectangle, by Liang-Barsky clipping.
segment_enters_rect <- function(x0, y0, x1, y1, xmin, ymin, xmax, ymax) {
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
  exit - enter > 1e-6
}

# The leader each placed label of one engine call is drawn with, as the grob
# draws it: from the edge of the nearest disc to the nearest point of the box,
# when that point lies more than the leader threshold beyond the disc. One row
# per label with a leader, by its row in the call, counting the other nodes
# and the other labels' boxes the leader runs through. A node the grob marks
# square is the square it is drawn as, of half side its outline.
leader_crossings <- function(call) {
  labels <- call$labels
  nodes <- call$nodes
  placed <- call$placed
  xmin <- placed$x - labels$width / 2
  xmax <- placed$x + labels$width / 2
  ymin <- placed$y - labels$height / 2
  ymax <- placed$y + labels$height / 2

  rows <- lapply(seq_len(nrow(labels)), function(i) {
    own <- which.min((nodes$x - labels$x[[i]])^2 + (nodes$y - labels$y[[i]])^2)
    radius <- nodes$radius[[own]]
    near_x <- min(max(labels$x[[i]], xmin[[i]]), xmax[[i]])
    near_y <- min(max(labels$y[[i]], ymin[[i]]), ymax[[i]])
    length <- sqrt((near_x - labels$x[[i]])^2 + (near_y - labels$y[[i]])^2)
    if (length - radius <= call$leader) {
      return(NULL)
    }
    start_x <- labels$x[[i]] + radius * (near_x - labels$x[[i]]) / length
    start_y <- labels$y[[i]] + radius * (near_y - labels$y[[i]]) / length

    others <- setdiff(seq_len(nrow(nodes)), own)
    square <- nodes$square %||% logical(nrow(nodes))
    discs <- sum(vapply(
      others,
      function(j) {
        if (square[[j]] %in% TRUE) {
          half <- square_half_side(nodes, j)
          return(segment_enters_rect(
            start_x,
            start_y,
            near_x,
            near_y,
            nodes$x[[j]] - half,
            nodes$y[[j]] - half,
            nodes$x[[j]] + half,
            nodes$y[[j]] + half
          ))
        }
        point_segment_distance(
          nodes$x[[j]],
          nodes$y[[j]],
          start_x,
          start_y,
          near_x,
          near_y
        ) <
          nodes$radius[[j]]
      },
      logical(1)
    ))
    boxes <- sum(vapply(
      setdiff(seq_len(nrow(labels)), i),
      function(k) {
        segment_enters_rect(
          start_x,
          start_y,
          near_x,
          near_y,
          xmin[[k]],
          ymin[[k]],
          xmax[[k]],
          ymax[[k]]
        )
      },
      logical(1)
    ))
    data.frame(label = i, discs = discs, boxes = boxes)
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) {
    out <- data.frame(label = integer(), discs = integer(), boxes = integer())
  }
  out
}

# The half side of the square node `j` is drawn as: its outline, or its radius
# where the outline is unknown.
square_half_side <- function(nodes, j) {
  outline <- nodes$outline[[j]] %||% NA_real_
  if (is.finite(outline)) outline else nodes$radius[[j]]
}

# The rows of the placed boxes of one engine call that overlap a square node,
# measured against the square the node is drawn as.
square_overlaps <- function(call) {
  labels <- call$labels
  nodes <- call$nodes
  placed <- call$placed
  square <- which(nodes$square %in% TRUE)
  hits <- integer()
  for (i in seq_len(nrow(labels))) {
    for (j in square) {
      half <- square_half_side(nodes, j)
      ox <- min(placed$x[[i]] + labels$width[[i]] / 2, nodes$x[[j]] + half) -
        max(placed$x[[i]] - labels$width[[i]] / 2, nodes$x[[j]] - half)
      oy <- min(placed$y[[i]] + labels$height[[i]] / 2, nodes$y[[j]] + half) -
        max(placed$y[[i]] - labels$height[[i]] / 2, nodes$y[[j]] - half)
      if (ox > 0 && oy > 0) {
        hits <- union(hits, i)
      }
    }
  }
  hits
}

six_paths_dag <- function() {
  dagify(
    y ~ x + m + c1 + c2,
    m ~ x,
    x ~ c1 + c2,
    c2 ~ u,
    exposure = "x",
    outcome = "y",
    labels = c(
      x = "Exposure",
      y = "Outcome",
      m = "Mediator",
      c1 = "Confounder one",
      c2 = "Confounder two",
      u = "Unmeasured"
    )
  )
}

seven_adjust_dag <- function() {
  dagify(
    y ~ x + z2 + w2 + w1,
    x ~ z1 + w1 + w2,
    z1 ~ w1 + v,
    z2 ~ w2 + v,
    w1 ~ ~w2,
    exposure = "x",
    outcome = "y",
    labels = c(
      x = "Exposure",
      y = "Outcome",
      z1 = "Zed one",
      z2 = "Zed two",
      w1 = "Double-u one",
      w2 = "Double-u two",
      v = "Vee"
    )
  )
}

# Leader crossings ------------------------------------------------------------

test_that("a leader through another node's disc counts against its label", {
  nodes <- data.frame(x = c(10, 30), y = c(10, 10), radius = c(3, 3))
  boxes <- data.frame(xmin = 40, ymin = 8, xmax = 50, ymax = 12)
  bounds <- c(0, 0, 100, 100)

  # the box itself is clear of everything
  expect_identical(label_box_overlap_counts(boxes, nodes, no_edges, bounds), 0L)

  # its leader from the first disc runs straight through the second
  leaders <- data.frame(x0 = 13, y0 = 10, x1 = 40, y1 = 10, node = 1L)
  expect_identical(
    label_box_overlap_counts(boxes, nodes, no_edges, bounds, leaders),
    1L
  )

  # a leader that clears the second disc counts nothing
  leaders <- data.frame(x0 = 13, y0 = 10, x1 = 40, y1 = 30, node = 1L)
  boxes <- data.frame(xmin = 40, ymin = 28, xmax = 50, ymax = 32)
  expect_identical(
    label_box_overlap_counts(boxes, nodes, no_edges, bounds, leaders),
    0L
  )
})

test_that("a leader under another label's box counts against its label", {
  nodes <- data.frame(x = 10, y = 10, radius = 3)
  boxes <- data.frame(
    xmin = c(40, 20),
    ymin = c(8, 5),
    xmax = c(50, 30),
    ymax = c(12, 15)
  )
  bounds <- c(0, 0, 100, 100)
  leaders <- data.frame(
    x0 = c(13, NA),
    y0 = c(10, NA),
    x1 = c(40, NA),
    y1 = c(10, NA),
    node = c(1L, 1L)
  )

  # the first label's leader runs under the second label's box; the second
  # label, drawn without a leader, is not charged for it
  expect_identical(
    label_box_overlap_counts(boxes, nodes, no_edges, bounds, leaders),
    c(1L, 0L)
  )
})

# The boxes `place_dag_labels()` returned for `labels`, and the leaders the
# grob would draw to them, with the nodes and boxes each leader runs through
# and the overlap count of each label against the drawing.
engine_placement <- function(labels, nodes, bounds, reach = 9, leader = 5) {
  placed <- place_dag_labels(
    labels,
    nodes,
    no_edges,
    bounds,
    reach = reach,
    leader = leader
  )
  boxes <- data.frame(
    xmin = placed$x - labels$width / 2,
    ymin = placed$y - labels$height / 2,
    xmax = placed$x + labels$width / 2,
    ymax = placed$y + labels$height / 2
  )
  radius <- nearest_node_radius(labels$x, labels$y, nodes)
  leaders <- label_leader_segments(boxes, labels$x, labels$y, radius, leader)
  leaders$node <- nearest_node_index(labels$x, labels$y, nodes)
  list(
    placed = placed,
    boxes = boxes,
    leaders = leaders,
    through_nodes = leader_node_crossings(
      leaders$x0,
      leaders$y0,
      leaders$x1,
      leaders$y1,
      nodes,
      leaders$node
    ),
    under_boxes = leader_box_crossings(leaders, boxes),
    counts = label_box_overlap_counts(boxes, nodes, no_edges, bounds, leaders)
  )
}

test_that("a candidate whose leader runs through another node is ranked past every other band", {
  # the label's own node at the origin and another node on the positive x
  # axis; two boxes the same distance out on either side, so the one to the
  # east has its leader through the other node and the one to the west does
  # not, and nothing else separates them
  nodes <- data.frame(x = c(0, 20), y = c(0, 0), radius = c(3, 3))
  cand <- list(
    anchor = c("e", "w"),
    rank = c(0, 0),
    x = c(40, -40),
    y = c(0, 0),
    xmin = c(36, -44),
    ymin = c(-2, -2),
    xmax = c(44, -36),
    ymax = c(2, 2)
  )
  scored <- score_label_candidates(
    cand,
    nodes,
    label_ink_points(no_edges),
    c(-60, -30, 60, 30),
    eval(formals(place_dag_labels)$weights),
    own = list(x = 0, y = 0, radius = 3),
    reach = 9,
    leader = 5
  )

  expect_false(any(scored$violating))
  expect_identical(scored$band[[1]] - scored$band[[2]], label_crossing_band)
  expect_gt(label_crossing_band, max(scored$band[[2]], 6))
})

test_that("a leader is measured against a square node as the square", {
  # a leader that cuts the corner of the square drawn at (20, 0) while
  # passing more than the radius from its center
  nodes <- data.frame(
    x = c(0, 20),
    y = c(0, 0),
    radius = c(3, 3),
    outline = c(NA, 3),
    square = c(FALSE, TRUE)
  )
  expect_identical(leader_node_crossings(17.5, 8, 25.5, 0, nodes, 1L), 1L)
  nodes$square <- FALSE
  expect_identical(leader_node_crossings(17.5, 8, 25.5, 0, nodes, 1L), 0L)

  # a leader that misses the square and the disc counts nothing either way
  nodes$square <- c(FALSE, TRUE)
  expect_identical(leader_node_crossings(17.5, 10, 27.5, 0, nodes, 1L), 0L)
  # the node a leader starts from never counts
  expect_identical(leader_node_crossings(17.5, 8, 25.5, 0, nodes, 2L), 0L)
})

test_that("a label whose only spots lie behind another node is reported", {
  # a strip 12 mm tall with a second node just east of the label's own: every
  # spot the 20 x 5 box fits in is past that node, so its leader runs
  # through it whether the node is a disc or a square
  labels <- data.frame(id = "a", x = 10, y = 50, width = 20, height = 5)
  nodes <- data.frame(x = c(10, 22), y = c(50, 50), radius = 3)
  bounds <- c(0, 44, 120, 56)

  for (square in c(FALSE, TRUE)) {
    nodes$square <- c(FALSE, square)
    nodes$outline <- 3
    drawn <- engine_placement(labels, nodes, bounds)
    expect_identical(
      label_box_overlap_counts(drawn$boxes, nodes, no_edges, bounds),
      0L
    )
    expect_identical(drawn$through_nodes, 1L)
    expect_identical(drawn$counts, 1L)
  }

  # with room above the pair the label takes a spot whose leader crosses
  # nothing
  drawn <- engine_placement(labels, nodes, c(0, 0, 120, 100))
  expect_identical(drawn$counts, 0L)
})

test_that("a label keeps off a spot whose leader would run under a placed box", {
  # Label `a` has a free spot beside its own node, south-west of it, and a
  # cheaper-looking one to the south-east whose leader would run under the
  # box `c` is placed in. A leader under a box is the last resort, so `a`
  # stays beside its node.
  labels <- data.frame(
    id = c("a", "b", "c", "d"),
    x = c(14, 14, 23, 4),
    y = c(23, 15, 23, 23),
    width = c(8, 20, 20, 8),
    height = 4
  )
  nodes <- data.frame(x = labels$x, y = labels$y, radius = 3)
  drawn <- engine_placement(labels, nodes, c(0, 0, 40, 30))

  expect_identical(drawn$under_boxes, integer(4))
  expect_identical(drawn$through_nodes, integer(4))
  expect_identical(drawn$counts, integer(4))
})

test_that("a label left with a crossing leader takes its spot back from the one label blocking it", {
  # Label `c` is placed first, on the spot north-east of node `a` that `a`
  # needs to sit beside its own node. Every other spot of `a` either runs
  # its leader under a placed box or through a node, and `c` has a spot of
  # its own to move to, so the repair stage ejects `c` and hands the spot
  # to `a`.
  labels <- data.frame(
    id = c("a", "b", "c"),
    x = c(10, 6, 21),
    y = c(5, 15, 6),
    width = 12,
    height = 4
  )
  nodes <- data.frame(x = labels$x, y = labels$y, radius = 3)
  drawn <- engine_placement(labels, nodes, c(0, 0, 40, 20))

  expect_identical(drawn$placed$anchor[[1]], "ne")
  expect_true(is.na(drawn$leaders$x0[[1]]))
  expect_identical(drawn$counts, integer(3))
})

test_that("a clear-leader ejection settles the blocker without the panel grid", {
  # The scene above: `a`'s leader crosses, and the ejection that frees its
  # spot moves `c`, which settles among the candidates it already holds. No
  # label is left violating or occluding, so nothing builds the panel grid,
  # and the blocker of a clear-leader ejection is not offered it either.
  labels <- data.frame(
    id = c("a", "b", "c"),
    x = c(10, 6, 21),
    y = c(5, 15, 6),
    width = 12,
    height = 4
  )
  nodes <- data.frame(x = labels$x, y = labels$y, radius = 3)
  counter <- new.env(parent = emptyenv())
  counter$grids <- 0L
  withr::local_options(ggdag_label_grid_counter = counter)
  suppressMessages(trace(
    "label_grid_candidates",
    where = asNamespace("ggdag"),
    tracer = quote({
      counter <- getOption("ggdag_label_grid_counter")
      counter$grids <- counter$grids + 1L
    }),
    print = FALSE
  ))
  withr::defer(
    suppressMessages(untrace(
      "label_grid_candidates",
      where = asNamespace("ggdag")
    ))
  )

  drawn <- engine_placement(labels, nodes, c(0, 0, 40, 20))
  expect_identical(drawn$placed$anchor[[1]], "ne")
  expect_identical(drawn$counts, integer(3))
  expect_identical(counter$grids, 0L)
})

test_that("the ten-node scene at 4 x 3 hands Medication the spot Outcome held", {
  skip_on_cran()
  skip_unless_reference_label_font()
  skip_if_not_installed("ggarrow")

  # Outcome takes the spot Medication needs before Medication is placed, and
  # Medication's other spots all run their leaders through a node or under a
  # box; the repair stage moves Outcome to a spot of its own and gives the
  # spot to Medication. Without that, Medication settles where Treatment
  # would sit and leaves Treatment on the drawing. Blood pressure's leader
  # runs through a disc whatever the repair does.
  capture <- withCallingHandlers(
    perf_dag_capture(perf_ten_node_dag(), "spline", c(4, 3)),
    ggdag_label_unresolved_warning = function(cnd) rlang::cnd_muffle(cnd)
  )
  inputs <- capture$inputs
  boxes <- capture$placement$boxes
  boxes <- data.frame(
    label = boxes$label,
    xmin = boxes$x - boxes$width / 2,
    ymin = boxes$y - boxes$height / 2,
    xmax = boxes$x + boxes$width / 2,
    ymax = boxes$y + boxes$height / 2
  )
  radius <- nearest_node_radius(
    inputs$labels$x,
    inputs$labels$y,
    inputs$nodes
  )
  leaders <- label_leader_segments(
    boxes,
    inputs$labels$x,
    inputs$labels$y,
    radius,
    inputs$leader
  )
  leaders$node <- nearest_node_index(
    inputs$labels$x,
    inputs$labels$y,
    inputs$nodes
  )
  counts <- label_box_overlap_counts(
    boxes,
    inputs$nodes,
    inputs$edges,
    inputs$bounds,
    leaders
  )
  names(counts) <- boxes$label

  expect_identical(unname(counts[c("Medication", "Outcome")]), c(0L, 0L))
  expect_identical(capture$placement$unresolved, "Blood pressure")
})

test_that("no draw leaves a leader through a disc or under a label silently", {
  skip_on_cran()
  skip_unless_reference_label_font()

  # In the ten-node scene at 4 x 3, Blood pressure's box is clear and its
  # leader runs through a disc, so the leader alone has to make it
  # unresolved. The other scenes are expected to have crossings or none, as
  # the placement makes them.
  scenes <- list(
    "ten-node at 4 x 3" = list(
      plot = perf_label_plot(perf_ten_node_dag()),
      size = c(4, 3),
      leader_only = TRUE
    ),
    "six-node paths at 10 x 7" = list(
      plot = ggdag_paths(six_paths_dag(), use_labels = TRUE),
      size = c(10, 7)
    ),
    "seven-node adjustment sets at 8 x 5" = list(
      plot = ggdag_adjustment_set(seven_adjust_dag(), use_labels = TRUE),
      size = c(8, 5)
    ),
    "seven-node adjustment sets at 10 x 5" = list(
      plot = ggdag_adjustment_set(seven_adjust_dag(), use_labels = TRUE),
      size = c(10, 5)
    )
  )

  for (name in names(scenes)) {
    drawn <- traced_label_draw(scenes[[name]]$plot, scenes[[name]]$size)
    expect_gt(length(drawn$calls), 0)
    crossed <- 0
    leader_only <- 0
    unreported <- integer()
    for (call in drawn$calls) {
      crossings <- leader_crossings(call)
      flagged <- crossings$label[crossings$discs + crossings$boxes > 0]
      crossed <- crossed + length(flagged)
      leader_only <- leader_only + length(intersect(flagged, clear_boxes(call)))
      unreported <- c(unreported, unreported_labels(call, flagged))
    }
    if (isTRUE(scenes[[name]]$leader_only)) {
      expect_gt(
        leader_only,
        0,
        label = paste(name, "clear boxes with a crossing leader")
      )
    }
    # every label drawn with a crossing leader is reported as unresolved, by
    # its row, and the draw that leaves one warns
    expect_identical(
      unreported,
      integer(),
      label = paste(name, "labels with a crossing leader left unreported")
    )
    expect_true(
      crossed == 0 || length(drawn$warnings) > 0,
      label = paste(
        name,
        "draws",
        crossed,
        "leader crossings with",
        length(drawn$warnings),
        "warnings"
      )
    )
  }
})

# Square nodes ----------------------------------------------------------------

test_that("a box over the corner of a square node counts against its label", {
  nodes <- data.frame(
    x = 20,
    y = 20,
    radius = 3,
    outline = 3,
    square = TRUE
  )
  # the box's corner clears the disc of the node's radius by more than the
  # margin but sits inside the square the node is drawn as
  boxes <- data.frame(xmin = 22.6, ymin = 22.6, xmax = 32.6, ymax = 27.6)
  bounds <- c(0, 0, 100, 100)

  expect_identical(label_box_overlap_counts(boxes, nodes, no_edges, bounds), 1L)

  # the same box beside a circle node of that radius is clear
  nodes$square <- FALSE
  expect_identical(label_box_overlap_counts(boxes, nodes, no_edges, bounds), 0L)
})

test_that("the engine keeps a box clear of a square node's corners", {
  labels <- data.frame(id = "a", x = 50, y = 50, width = 20, height = 5)
  nodes <- data.frame(
    x = 50,
    y = 50,
    radius = 6,
    outline = 6,
    square = TRUE
  )
  bounds <- c(0, 0, 100, 100)

  # with only the diagonal anchors, the ring 1 boxes put their facing corner
  # at radius + gap along the diagonal, inside the square's corner
  res <- place_dag_labels(labels, nodes, no_edges, bounds, n_angles = 4L)

  xmin <- res$x - 10
  xmax <- res$x + 10
  ymin <- res$y - 2.5
  ymax <- res$y + 2.5
  gap_x <- max(44 - xmax, xmin - 56, 0)
  gap_y <- max(44 - ymax, ymin - 56, 0)
  expect_gte(sqrt(gap_x^2 + gap_y^2), 0.5)
})

test_that("no draw leaves a box over a square node silently", {
  skip_on_cran()
  skip_unless_reference_label_font()

  butterfly <- butterfly_bias(
    x = "Education",
    y = "Diabetes",
    a = "Income during Childhood",
    b = "Genetic Risk \nfor Diabetes",
    m = "Mother's Diabetes"
  )
  scenes <- list(
    "butterfly adjustment sets at 10 x 6" = list(
      plot = ggdag_adjustment_set(
        butterfly,
        use_labels = TRUE,
        use_text = FALSE
      ),
      size = c(10, 6)
    ),
    "seven-node adjustment sets at 10 x 6" = list(
      plot = ggdag_adjustment_set(
        seven_adjust_dag(),
        use_labels = TRUE,
        use_text = FALSE
      ),
      size = c(10, 6)
    )
  )

  for (name in names(scenes)) {
    drawn <- traced_label_draw(scenes[[name]]$plot, scenes[[name]]$size)
    squares <- sum(vapply(
      drawn$calls,
      function(call) sum(call$nodes$square %in% TRUE),
      numeric(1)
    ))
    expect_gt(squares, 0)
    overlaps <- 0
    unreported <- integer()
    for (call in drawn$calls) {
      flagged <- square_overlaps(call)
      overlaps <- overlaps + length(flagged)
      unreported <- c(unreported, unreported_labels(call, flagged))
    }
    expect_identical(
      unreported,
      integer(),
      label = paste(name, "labels over a square node left unreported")
    )
    expect_true(
      overlaps == 0 || length(drawn$warnings) > 0,
      label = paste(
        name,
        "draws",
        overlaps,
        "boxes over square nodes with",
        length(drawn$warnings),
        "warnings"
      )
    )
  }
})

# Argument checks -------------------------------------------------------------

test_that("the automatic label geoms check max.overlaps when they are built", {
  skip_if_slow()
  for (geom in list(
    geom_dag_label_auto,
    geom_dag_label_auto2,
    geom_dag_text_auto
  )) {
    for (bad in list(
      NA,
      NA_real_,
      -1,
      "a",
      c(0, 1, 2),
      NULL,
      TRUE,
      grid::unit(3, "mm")
    )) {
      expect_error(
        geom(max.overlaps = bad),
        class = "ggdag_type_error",
        label = deparse(bad)
      )
    }
    for (good in list(Inf, 0, 3, 2L)) {
      expect_no_error(geom(max.overlaps = good))
    }
  }
})

test_that("the automatic label geoms check gap when they are built", {
  skip_if_slow()
  for (geom in list(
    geom_dag_label_auto,
    geom_dag_label_auto2,
    geom_dag_text_auto
  )) {
    for (bad in list(
      NA,
      NA_real_,
      -1,
      "a",
      c(1, 2),
      NULL,
      Inf,
      grid::unit(2, "mm")
    )) {
      expect_error(
        geom(gap = bad),
        class = "ggdag_type_error",
        label = deparse(bad)
      )
    }
    for (good in list(0, 2, 3L)) {
      expect_no_error(geom(gap = good))
    }
  }
})

test_that("the automatic label geoms name the function called in their errors", {
  skip_if_slow()
  for (name in c(
    "geom_dag_label_auto",
    "geom_dag_label_auto2",
    "geom_dag_text_auto"
  )) {
    for (args in list(
      list(gap = -1),
      list(max.overlaps = -1),
      list(min.segment.length = -1),
      list(wrap = -1)
    )) {
      cnd <- rlang::catch_cnd(
        eval(rlang::call2(name, !!!args)),
        classes = "error"
      )
      expect_s3_class(cnd, "ggdag_type_error")
      expect_identical(
        cnd$call[[1]],
        as.name(name),
        label = paste(name, names(args))
      )
    }
  }
})

test_that("the unresolved warning names every label it leaves out", {
  expect_warning(
    warn_unresolved_labels(character(0), "Exposure"),
    "1 label could not be placed clear of the drawing: .*Exposure",
    class = "ggdag_label_unresolved_warning"
  )
})

# Label types -----------------------------------------------------------------

typed_label_dag <- function() {
  dagify(y ~ x + m, m ~ x) |>
    tidy_dagitty() |>
    dplyr::mutate(
      est = c(x = 0.5, m = 1.25, y = NA)[name],
      n = match(name, c("x", "m", "y")),
      when = as.Date("2020-01-01") + n,
      flag = name == "x"
    )
}

test_that("the automatic label geoms draw labels that are not character", {
  skip_if_slow()
  dag <- typed_label_dag()
  mappings <- list(
    double = ggplot2::aes(label = est),
    integer = ggplot2::aes(label = n),
    logical = ggplot2::aes(label = flag),
    date = ggplot2::aes(label = when)
  )
  for (geom in list(geom_dag_label_auto, geom_dag_text_auto)) {
    for (type in names(mappings)) {
      p <- ggplot2::ggplot(dag, aes_dag()) +
        geom_dag_edges() +
        geom_dag_point() +
        geom(mappings[[type]])
      data <- ggplot2::layer_data(p, 4)
      labels <- data$label[data$ggdag_role == "label"]
      expect_type(labels, "character")
      expect_false(any(labels %in% "NA"), label = type)
    }
  }

  # a missing value stays missing, so its node draws no label
  p <- ggplot2::ggplot(dag, aes_dag()) +
    geom_dag_point() +
    geom_dag_label_auto(ggplot2::aes(label = est))
  data <- ggplot2::layer_data(p, 2)
  expect_setequal(data$label[data$ggdag_role == "label"], c("0.5", "1.25"))
})

test_that("the repel label geoms draw labels that are not character", {
  skip_if_slow()
  dag <- typed_label_dag()
  for (geom in list(geom_dag_label_repel, geom_dag_text_repel)) {
    p <- ggplot2::ggplot(dag, aes_dag()) +
      geom_dag_edges() +
      geom_dag_point() +
      geom(ggplot2::aes(label = n))
    data <- ggplot2::layer_data(p, 4)
    expect_true(all(c("1", "2", "3") %in% data$label))
  }
})

# Panels and blank labels -----------------------------------------------------

labelled_triangle <- function() {
  dagify(
    y ~ x + m,
    m ~ x,
    labels = c(x = "Exposure", m = "Mediator", y = "Outcome")
  )
}

test_that("a panel with no room draws no labels rather than failing", {
  skip_if_slow()
  skip_if_not_installed("ragg")

  for (size in list(c(0.6, 0.6), c(0.3, 0.3), c(3, 0.4), c(0.4, 3))) {
    file <- tempfile(fileext = ".png")
    open_test_ragg(file, size[[1]], size[[2]], res = 100)
    expect_no_error(print(ggdag(labelled_triangle(), use_labels = TRUE)))
    grDevices::dev.off()
    unlink(file)
  }
})

test_that("labels that are only white space are drawn like empty ones", {
  skip_if_slow()
  skip_if_not_installed("ragg")

  dag <- dagify(
    y ~ x + m,
    m ~ x,
    z ~ x,
    labels = c(x = "Exposure", m = " ", y = "\n", z = "\u00a0\t")
  )
  plot <- ggplot2::ggplot(dag, aes_dag()) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_label_auto()

  file <- tempfile(fileext = ".png")
  open_test_ragg(file, 7, 5, res = 100)
  withr::defer({
    grDevices::dev.off()
    unlink(file)
  })
  gtable <- ggplot2::ggplot_gtable(ggplot2::ggplot_build(plot))
  grid::grid.newpage()
  forced <- grid::forceGrob(gtable)
  tree <- grid::getGrob(forced, "dag_labels_auto", grep = TRUE, global = TRUE)
  names <- vapply(tree$children, function(child) child$name, character(1))
  texts <- tree$children[grepl("text", names)]
  expect_identical(
    unname(vapply(
      texts,
      function(text) as.character(text$label),
      character(1)
    )),
    "Exposure"
  )
  expect_length(tree$children[grepl("roundrect", names)], 1)
})
