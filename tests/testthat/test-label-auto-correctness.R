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

# Every call of `place_dag_labels()` one `print()` of `plot` makes, with its
# result, and the unresolved-label warnings that draw signals. The tracer runs
# inside the engine's frame, so it reaches the store through an option.
traced_label_draw <- function(plot, size) {
  store <- new.env(parent = emptyenv())
  store$calls <- list()
  withr::local_options(ggdag_label_correctness_capture = store)
  suppressMessages(trace(
    "place_dag_labels",
    where = asNamespace("ggdag"),
    exit = quote({
      store <- getOption("ggdag_label_correctness_capture")
      store$calls[[length(store$calls) + 1]] <- list(
        labels = labels,
        nodes = nodes,
        leader = leader,
        placed = returnValue()
      )
    }),
    print = FALSE
  ))
  withr::defer(
    suppressMessages(untrace("place_dag_labels", where = asNamespace("ggdag")))
  )

  file <- tempfile(fileext = ".png")
  open_test_ragg(file, size[[1]], size[[2]], res = 150)
  withr::defer({
    grDevices::dev.off()
    unlink(file)
  })

  warnings <- list()
  withCallingHandlers(
    print(plot),
    ggdag_label_unresolved_warning = function(cnd) {
      # jarl-ignore undesirable_operator: the handler records into the local state
      warnings[[length(warnings) + 1]] <<- cnd
      rlang::cnd_muffle(cnd)
    }
  )
  list(calls = store$calls, warnings = warnings)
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
# per label with a leader, counting the other nodes' discs and the other
# labels' boxes the leader runs through.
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
    discs <- sum(vapply(
      others,
      function(j) {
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
    data.frame(label = labels$id[[i]], discs = discs, boxes = boxes)
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) {
    out <- data.frame(label = character(), discs = integer(), boxes = integer())
  }
  out
}

# The overlap of each placed box with each square node of one engine call,
# measured against the square the node is drawn as: a half side of the
# node's outline.
square_overlaps <- function(call) {
  labels <- call$labels
  nodes <- call$nodes
  placed <- call$placed
  square <- which(nodes$square %in% TRUE)
  hits <- 0L
  for (i in seq_len(nrow(labels))) {
    for (j in square) {
      half <- nodes$outline[[j]]
      ox <- min(placed$x[[i]] + labels$width[[i]] / 2, nodes$x[[j]] + half) -
        max(placed$x[[i]] - labels$width[[i]] / 2, nodes$x[[j]] - half)
      oy <- min(placed$y[[i]] + labels$height[[i]] / 2, nodes$y[[j]] + half) -
        max(placed$y[[i]] - labels$height[[i]] / 2, nodes$y[[j]] - half)
      if (ox > 0 && oy > 0) {
        hits <- hits + 1L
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

test_that("no draw leaves a leader through a disc or under a label silently", {
  skip_on_cran()
  skip_unless_reference_label_font()

  scenes <- list(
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
    crossings <- do.call(rbind, lapply(drawn$calls, leader_crossings))
    crossed <- sum(crossings$discs) + sum(crossings$boxes)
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
    overlaps <- sum(vapply(drawn$calls, square_overlaps, integer(1)))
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
  for (geom in list(
    geom_dag_label_auto,
    geom_dag_label_auto2,
    geom_dag_text_auto
  )) {
    for (bad in list(NA, NA_real_, -1, "a", c(0, 1, 2), NULL, TRUE)) {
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
  for (geom in list(
    geom_dag_label_auto,
    geom_dag_label_auto2,
    geom_dag_text_auto
  )) {
    for (bad in list(NA, NA_real_, -1, "a", c(1, 2), NULL, Inf)) {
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
  skip_if_not_installed("ragg")

  dag <- dagify(
    y ~ x + m,
    m ~ x,
    labels = c(x = "Exposure", m = " ", y = "\n")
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
