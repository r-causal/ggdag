# Tests for the automatic label placement layer machinery to be implemented
# in R/label_auto.R on top of the pure engine place_dag_labels():
#
# * StatNodesLabelAuto emits role-tagged rows in one data frame, with a
#   ggdag_role column taking the values "label" (one row per labelled node),
#   "node" (every node, carrying the discovered node_size), and "edge"
#   (ordered polyline points tracing each drawn edge, keyed by edge_id).
#   Positions stay in data units; conversion to mm happens at draw time.
# * GeomDagLabelAuto partitions by role at draw time, measures label grobs,
#   calls place_dag_labels(), and draws rounded-rect labels with a border in
#   the text colour (none for geom_dag_label_auto2()), text, and leader
#   segments inside a gTree with a makeContent method.
# * geom_dag_label_auto() / geom_dag_text_auto() are dag_layer()-wrapped
#   constructors that discover node size and edge geometry from the plot and
#   participate in the debug_repel_points overlay.
# * dag_node_aware() tags a label geom constructor with a "dag_node_aware"
#   attribute so geom_dag()'s label branch threads node-aware parameters to
#   any tagged function, replacing the identical() chain over the repel
#   constructors.
#
# Everything here is snapshot-free except the expect_doppelganger() visual
# baselines, which write NEW files under _snaps/label-auto-geom/ the first
# time they pass.

# A mediation triangle on fixed coordinates with a label on every node.
labelled_triangle <- function() {
  dagify(
    y ~ m + x,
    m ~ x,
    exposure = "x",
    outcome = "y",
    labels = c(x = "Exposure", m = "Mediator", y = "Outcome"),
    coords = list(x = c(x = 0, m = 1, y = 2), y = c(x = 0, m = 1, y = 0))
  )
}

# The same shape with labels on only two of the three nodes.
partially_labelled_dag <- function() {
  dagify(
    y ~ x + z,
    x ~ z,
    labels = c(x = "Exposure", y = "Outcome"),
    coords = list(x = c(x = 0, z = 1, y = 2), y = c(x = 0, z = 1, y = 0))
  )
}

# The layer of `plot` computed by the automatic label stat.
auto_layer_index <- function(plot) {
  which(purrr::map_lgl(plot$layers, \(layer) {
    inherits(layer$stat, "StatNodesLabelAuto")
  }))
}

# The built data of the automatic label layer of `plot`.
auto_stat_data <- function(plot) {
  index <- auto_layer_index(plot)
  expect_length(index, 1)
  ggplot2::layer_data(plot, index)
}

# Every text grob in `grob`, flattened to one data frame row per grob with
# the drawn label and the raw unit values of its position. Unit values are
# only compared between renders at the same device size, so they need no
# conversion.
collect_text_grobs <- function(grob) {
  if (inherits(grob, "text")) {
    return(list(
      data.frame(
        label = as.character(grob$label),
        x = as.numeric(grob$x),
        y = as.numeric(grob$y),
        stringsAsFactors = FALSE
      )
    ))
  }
  children <- grob$children
  if (is.null(children)) {
    return(list())
  }
  unlist(lapply(children, collect_text_grobs), recursive = FALSE)
}

# The text grobs `plot` draws on a fixed-size headless device, sorted so grob
# order cannot decide a comparison.
rendered_text_grobs <- function(plot) {
  file <- tempfile(fileext = ".png")
  grDevices::png(file, width = 700, height = 600)
  on.exit(
    {
      grDevices::dev.off()
      unlink(file)
    },
    add = TRUE
  )

  print(plot)
  grid::grid.force()
  scene <- grid::grid.grab()

  rows <- do.call(rbind, collect_text_grobs(scene))
  rows <- rows[order(rows$label, rows$x, rows$y), , drop = FALSE]
  rownames(rows) <- NULL
  rows
}

no_edges <- data.frame(edge_id = character(), x = numeric(), y = numeric())

# Stat contract ---------------------------------------------------------------

test_that("the auto stat emits role-tagged label, node, and edge rows", {
  skip_if_slow()
  p <- ggplot(partially_labelled_dag(), aes_dag()) +
    geom_dag_point(size = 24) +
    geom_dag_edges_link() +
    geom_dag_label_auto(aes(label = label))

  stat_data <- auto_stat_data(p)

  expect_contains(names(stat_data), "ggdag_role")
  expect_setequal(unique(stat_data$ggdag_role), c("label", "node", "edge"))

  # Exactly one label row per labelled node: x and y carry labels, z does not.
  label_rows <- stat_data[stat_data$ggdag_role == "label", , drop = FALSE]
  expect_equal(nrow(label_rows), 2)
  expect_setequal(label_rows$label, c("Exposure", "Outcome"))
  expect_equal(anyDuplicated(label_rows[, c("x", "y")]), 0)

  # One node row per node, each carrying the node size discovered from the
  # geom_dag_point() layer.
  node_rows <- stat_data[stat_data$ggdag_role == "node", , drop = FALSE]
  expect_equal(nrow(node_rows), 3)
  coords <- pull_dag_data(tidy_dagitty(partially_labelled_dag())) |>
    dplyr::distinct(name, x, y)
  expect_setequal(
    paste(node_rows$x, node_rows$y),
    paste(coords$x, coords$y)
  )
  expect_contains(names(node_rows), "node_size")
  expect_equal(unique(node_rows$node_size), 24)

  # Edge rows trace each drawn edge: one consistent edge_id per edge, at
  # least two points each.
  edge_rows <- stat_data[stat_data$ggdag_role == "edge", , drop = FALSE]
  expect_contains(names(edge_rows), "edge_id")
  points_per_edge <- table(edge_rows$edge_id)
  expect_length(points_per_edge, 3)
  expect_true(all(points_per_edge >= 2))
})

test_that("auto stat edge rows carry the curvature a curved edge is drawn at", {
  skip_if_slow()
  dag <- dagify(
    b ~ a,
    labels = c(a = "Start", b = "End"),
    coords = list(x = c(a = 0, b = 2), y = c(a = 0, b = 0))
  ) |>
    tidy_dagitty() |>
    curve_edge("a", "b", 0.3)

  p <- ggdag(
    dag,
    edge_engine = "ggarrow",
    use_labels = TRUE,
    label_geom = geom_dag_label_auto
  )

  stat_data <- auto_stat_data(p)
  edge_rows <- stat_data[stat_data$ggdag_role == "edge", , drop = FALSE]

  expect_length(unique(edge_rows$edge_id), 1)

  # The edge is drawn as an arc, which grid bends in millimetres when the
  # plot is drawn, so it reaches the stat as the two ends of its chord and
  # the curvature it is drawn at, and the geom traces the arc itself.
  expect_equal(nrow(edge_rows), 2)
  expect_equal(edge_rows$curvature, c(0.3, 0.3))
  expect_setequal(paste(edge_rows$x, edge_rows$y), c("0 0", "2 0"))
})

test_that("auto stat edge rows carry the spec a routed edge is routed with", {
  dag <- dagify(
    y ~ x + m,
    m ~ x,
    u ~ ~v,
    labels = c(
      x = "Exposure",
      m = "Mediator",
      y = "Outcome",
      u = "Latent",
      v = "Latent cause"
    ),
    coords = list(
      x = c(x = 0, m = 1, y = 2, u = 0, v = 2),
      y = c(x = 0, m = 0, y = 0, u = 2, v = 2)
    )
  )
  p <- ggdag(
    dag,
    edge_engine = "ggarrow",
    edge_route = "spline",
    use_labels = TRUE,
    label_geom = geom_dag_label_auto
  )

  stat_data <- auto_stat_data(p)
  edge_rows <- stat_data[stat_data$ggdag_role == "edge", , drop = FALSE]
  expect_contains(
    names(edge_rows),
    c("route_style", "route_options", "route_layer_axis")
  )

  style <- if ("route_style" %in% names(edge_rows)) {
    edge_rows$route_style
  } else {
    rep(NA_character_, nrow(edge_rows))
  }

  # A routed edge is drawn along a path decided in millimetres at draw time,
  # so it reaches the stat as its two chord endpoints carrying how it is
  # routed. The geom routes it again from that spec, with the same router the
  # arrows are drawn with.
  routed <- edge_rows[!is.na(style), , drop = FALSE]
  expect_equal(nrow(routed), 6)
  expect_length(unique(routed$edge_id), 3)
  expect_true(all(routed$route_style == "spline"))
  # every field is the router's own, since the plot set none of them
  expect_true(all(vapply(
    routed$route_options,
    function(options) all(vapply(options, is.null, logical(1))),
    logical(1)
  )))
  expect_equal(routed$route_layer_axis, rep("auto", nrow(routed)))

  # the bidirected edge is drawn as an arc, which grid bends in millimetres
  # when the plot is drawn, so it reaches the stat as the two ends of its
  # chord and the curvature it is drawn at, and the geom traces the arc
  # itself; it carries no routing spec because it is never routed
  arc <- edge_rows[is.na(style), , drop = FALSE]
  expect_length(unique(arc$edge_id), 1)
  expect_equal(nrow(arc), 2)
  expect_length(unique(arc$curvature), 1)
  expect_false(is.na(arc$curvature[[1]]))

  # the node rows still carry the size of the discs the router routes around
  node_rows <- stat_data[stat_data$ggdag_role == "node", , drop = FALSE]
  expect_contains(names(node_rows), "node_size")
  expect_equal(unique(node_rows$node_size), 16)
})

test_that("the auto constructors return debug-enabled discovering dag layers", {
  constructors <- list(
    geom_dag_label_auto,
    geom_dag_label_auto2,
    geom_dag_text_auto
  )
  for (constructor in constructors) {
    wrapped <- constructor(aes(label = name))
    expect_s3_class(wrapped, "dag_layer")
    expect_setequal(wrapped$discover, c("node_size", "edge_geometry"))
    expect_true(wrapped$debug)
    expect_true(inherits(wrapped$stat, "StatNodesLabelAuto"))
  }
})

# Refactor guard --------------------------------------------------------------

test_that("StatNodesRepel output is unchanged through the edge_id refactor", {
  # This pins the exact built data of a repel layer as produced before
  # straight_edge_points() and drawn_edge_points() gained an edge_id column.
  # StatNodesRepel must drop that column before binding, so this test stays
  # green through the refactor.
  dag <- dagify(
    y ~ x + z,
    x ~ z,
    coords = list(x = c(x = 0, z = 1, y = 2), y = c(x = 0, z = 1, y = 0))
  )
  p <- ggplot(dag, aes_dag()) +
    geom_dag_point() +
    geom_dag_label_repel(
      aes(label = name),
      node_size = 16,
      n_edge_points = 3,
      n_node_points = 4,
      seed = 12
    )

  repel_data <- ggplot2::layer_data(p, 2)

  expect_identical(
    colnames(repel_data),
    c(
      "label",
      "x",
      "y",
      "PANEL",
      "group",
      "point.size",
      "colour",
      "fill",
      "size",
      "angle",
      "alpha",
      "family",
      "fontface",
      "lineheight",
      "hjust",
      "vjust",
      "linewidth",
      "linetype",
      "segment.linetype",
      "segment.size",
      "segment.curvature",
      "segment.angle",
      "segment.ncp",
      "segment.shape",
      "segment.square",
      "segment.squareShape",
      "segment.inflect",
      "segment.debug",
      "segment.colour",
      "segment.alpha"
    )
  )
  expect_equal(nrow(repel_data), 87)

  expected_x <- c(
    0,
    2,
    1,
    0.5,
    1,
    1.5,
    0.75,
    0.5,
    0.25,
    1.25,
    1.5,
    1.75,
    0,
    0.0075000000000000015,
    -0.0074999999999999971,
    -0.014999999999999999,
    -0.0075000000000000067,
    0.0074999999999999893,
    0.014999999999999999,
    1.8369701987210296e-18,
    -0.025980762113533153,
    -0.025980762113533163,
    -5.5109105961630888e-18,
    0.025980762113533149,
    0.025980762113533156,
    0.022500000000000003,
    -0.022499999999999992,
    -0.044999999999999998,
    -0.02250000000000002,
    0.022499999999999968,
    0.044999999999999998,
    3.6739403974420592e-18,
    -0.051961524227066305,
    -0.051961524227066326,
    -1.1021821192326178e-17,
    0.051961524227066298,
    0.051961524227066312,
    2,
    2.0074999999999998,
    1.9924999999999999,
    1.9850000000000001,
    1.9924999999999999,
    2.0074999999999998,
    2.0150000000000001,
    2,
    1.9740192378864669,
    1.9740192378864669,
    2,
    2.0259807621135333,
    2.0259807621135333,
    2.0225,
    1.9775,
    1.9550000000000001,
    1.9775,
    2.0225,
    2.0449999999999999,
    2,
    1.9480384757729337,
    1.9480384757729337,
    2,
    2.0519615242270661,
    2.0519615242270661,
    1,
    1.0075000000000001,
    0.99250000000000005,
    0.98499999999999999,
    0.99249999999999994,
    1.0075000000000001,
    1.0149999999999999,
    1,
    0.97401923788646683,
    0.97401923788646683,
    1,
    1.0259807621135331,
    1.0259807621135331,
    1.0225,
    0.97750000000000004,
    0.95499999999999996,
    0.97750000000000004,
    1.0225,
    1.0449999999999999,
    1,
    0.94803847577293365,
    0.94803847577293365,
    1,
    1.0519615242270663,
    1.0519615242270663
  )
  expected_y <- c(
    0,
    0,
    1,
    0,
    0,
    0,
    0.75,
    0.5,
    0.25,
    0.75,
    0.5,
    0.25,
    0,
    0.012990381056766578,
    0.01299038105676658,
    1.8369701987210296e-18,
    -0.012990381056766575,
    -0.012990381056766585,
    -3.6739403974420592e-18,
    0.029999999999999999,
    0.01500000000000001,
    -0.014999999999999993,
    -0.029999999999999999,
    -0.015000000000000013,
    0.014999999999999999,
    0.038971143170299732,
    0.038971143170299739,
    5.5109105961630896e-18,
    -0.038971143170299725,
    -0.038971143170299753,
    -1.1021821192326179e-17,
    0.059999999999999998,
    0.03000000000000002,
    -0.029999999999999985,
    -0.059999999999999998,
    -0.030000000000000027,
    0.029999999999999999,
    0,
    0.012990381056766578,
    0.01299038105676658,
    1.8369701987210296e-18,
    -0.012990381056766575,
    -0.012990381056766585,
    -3.6739403974420592e-18,
    0.029999999999999999,
    0.01500000000000001,
    -0.014999999999999993,
    -0.029999999999999999,
    -0.015000000000000013,
    0.014999999999999999,
    0.038971143170299732,
    0.038971143170299739,
    5.5109105961630896e-18,
    -0.038971143170299725,
    -0.038971143170299753,
    -1.1021821192326179e-17,
    0.059999999999999998,
    0.03000000000000002,
    -0.029999999999999985,
    -0.059999999999999998,
    -0.030000000000000027,
    0.029999999999999999,
    1,
    1.0129903810567666,
    1.0129903810567666,
    1,
    0.98700961894323347,
    0.98700961894323347,
    1,
    1.03,
    1.0149999999999999,
    0.98499999999999999,
    0.96999999999999997,
    0.98499999999999999,
    1.0149999999999999,
    1.0389711431702997,
    1.0389711431702997,
    1,
    0.9610288568297003,
    0.9610288568297003,
    1,
    1.0600000000000001,
    1.03,
    0.96999999999999997,
    0.93999999999999995,
    0.96999999999999997,
    1.03
  )

  expect_equal(repel_data$x, expected_x, tolerance = 1e-12)
  expect_equal(repel_data$y, expected_y, tolerance = 1e-12)
  expect_identical(repel_data$label, c("x", "y", "z", rep("", 84)))
  expect_equal(
    repel_data$point.size,
    c(rep(15.940224159402241, 3), rep(0, 84)),
    tolerance = 1e-12
  )
  expect_identical(repel_data$group, c(rep(-1L, 3), rep(NA_integer_, 84)))
  expect_identical(levels(repel_data$PANEL), "1")
  expect_identical(as.integer(repel_data$PANEL), rep(1L, 87))

  constant_columns <- list(
    colour = "black",
    fill = "white",
    size = 3.88,
    angle = 0,
    alpha = NA,
    family = "",
    fontface = 1,
    lineheight = 1.2,
    hjust = 0.5,
    vjust = 0.5,
    linewidth = 0.25,
    linetype = 1,
    segment.linetype = 1,
    segment.size = 0.5,
    segment.curvature = 0,
    segment.angle = 90,
    segment.ncp = 1,
    segment.shape = 0.5,
    segment.square = TRUE,
    segment.squareShape = 1,
    segment.inflect = FALSE,
    segment.debug = FALSE,
    segment.colour = "grey50",
    segment.alpha = 1
  )
  for (column in names(constant_columns)) {
    expect_equal(
      unique(repel_data[[column]]),
      constant_columns[[column]],
      info = column
    )
  }
})

test_that("StatNodesRepel with an arc edge layer is unchanged through the edge_id refactor", {
  # The sibling of the guard above for the drawn-edge path: the values were
  # produced before drawn_edge_points() gained an edge_id column, so the arc
  # tracing must come out unchanged.
  dag <- dagify(
    y ~ x + z,
    x ~ z,
    coords = list(x = c(x = 0, z = 1, y = 2), y = c(x = 0, z = 1, y = 0))
  )
  p <- ggplot(dag, aes_dag()) +
    geom_dag_point() +
    geom_dag_edges_arc() +
    geom_dag_label_repel(
      aes(label = name),
      node_size = 16,
      n_edge_points = 3,
      n_node_points = 4,
      seed = 12
    )

  repel_data <- ggplot2::layer_data(p, 3)

  expect_equal(nrow(repel_data), 87)
  expect_identical(repel_data$label, c("x", "y", "z", rep("", 84)))

  expected_x <- c(
    0,
    2,
    1,
    0.516384835131935,
    0.990205323144434,
    1.48361516486806,
    0.942013818307175,
    0.770035326475999,
    0.45839865343911,
    1.45839865343911,
    1.76024064962043,
    1.94201381830717,
    0,
    0.0075,
    -0.0075,
    -0.015,
    -0.00750000000000001,
    0.00749999999999999,
    0.015,
    1.83697019872103e-18,
    -0.0259807621135332,
    -0.0259807621135332,
    -5.51091059616309e-18,
    0.0259807621135331,
    0.0259807621135332,
    0.0225,
    -0.0225,
    -0.045,
    -0.0225,
    0.0225,
    0.045,
    3.67394039744206e-18,
    -0.0519615242270663,
    -0.0519615242270663,
    -1.10218211923262e-17,
    0.0519615242270663,
    0.0519615242270663,
    2,
    2.0075,
    1.9925,
    1.985,
    1.9925,
    2.0075,
    2.015,
    2,
    1.97401923788647,
    1.97401923788647,
    2,
    2.02598076211353,
    2.02598076211353,
    2.0225,
    1.9775,
    1.955,
    1.9775,
    2.0225,
    2.045,
    2,
    1.94803847577293,
    1.94803847577293,
    2,
    2.05196152422707,
    2.05196152422707,
    1,
    1.0075,
    0.9925,
    0.985,
    0.9925,
    1.0075,
    1.015,
    1,
    0.974019237886467,
    0.974019237886467,
    1,
    1.02598076211353,
    1.02598076211353,
    1.0225,
    0.9775,
    0.955,
    0.9775,
    1.0225,
    1.045,
    1,
    0.948038475772934,
    0.948038475772934,
    1,
    1.05196152422707,
    1.05196152422707
  )
  expected_y <- c(
    0,
    0,
    1,
    0.400412471746285,
    0.530275976096431,
    0.400412471746285,
    0.54160134656089,
    0.239759350379567,
    0.0579861816928252,
    0.942013818307175,
    0.770035326475999,
    0.45839865343911,
    0,
    0.0129903810567666,
    0.0129903810567666,
    1.83697019872103e-18,
    -0.0129903810567666,
    -0.0129903810567666,
    -3.67394039744206e-18,
    0.03,
    0.015,
    -0.015,
    -0.03,
    -0.015,
    0.015,
    0.0389711431702997,
    0.0389711431702997,
    5.51091059616309e-18,
    -0.0389711431702997,
    -0.0389711431702998,
    -1.10218211923262e-17,
    0.06,
    0.03,
    -0.03,
    -0.06,
    -0.03,
    0.03,
    0,
    0.0129903810567666,
    0.0129903810567666,
    1.83697019872103e-18,
    -0.0129903810567666,
    -0.0129903810567666,
    -3.67394039744206e-18,
    0.03,
    0.015,
    -0.015,
    -0.03,
    -0.015,
    0.015,
    0.0389711431702997,
    0.0389711431702997,
    5.51091059616309e-18,
    -0.0389711431702997,
    -0.0389711431702998,
    -1.10218211923262e-17,
    0.06,
    0.03,
    -0.03,
    -0.06,
    -0.03,
    0.03,
    1,
    1.01299038105677,
    1.01299038105677,
    1,
    0.987009618943233,
    0.987009618943233,
    1,
    1.03,
    1.015,
    0.985,
    0.97,
    0.985,
    1.015,
    1.0389711431703,
    1.0389711431703,
    1,
    0.9610288568297,
    0.9610288568297,
    1,
    1.06,
    1.03,
    0.97,
    0.94,
    0.97,
    1.03
  )

  expect_equal(repel_data$x, expected_x, tolerance = 1e-12)
  expect_equal(repel_data$y, expected_y, tolerance = 1e-12)
  expect_equal(
    repel_data$point.size,
    c(rep(15.940224159402241, 3), rep(0, 84)),
    tolerance = 1e-12
  )
})

# Node-aware registration -----------------------------------------------------

test_that("a custom function tagged with dag_node_aware() gets node-aware params", {
  recorded <- new.env(parent = emptyenv())
  recorder <- function(...) {
    recorded$args <- rlang::list2(...)
    NULL
  }
  aware <- dag_node_aware(recorder)

  geom_dag(
    use_labels = TRUE,
    label_geom = aware,
    node_size = 20,
    n_edge_points = 7,
    n_node_points = 5
  )

  expect_contains(
    names(recorded$args),
    c("mapping", "data", "size", "col", "show.legend")
  )
  expect_equal(recorded$args$node_size, 20)
  expect_equal(recorded$args$n_edge_points, 7)
  expect_equal(recorded$args$n_node_points, 5)
  expect_equal(recorded$args$box.padding, 0.5)
  expect_equal(recorded$args$max.overlaps, Inf)
})

test_that("an untagged custom function still gets only the common params", {
  recorded <- new.env(parent = emptyenv())
  recorder <- function(...) {
    recorded$args <- rlang::list2(...)
    NULL
  }

  geom_dag(use_labels = TRUE, label_geom = recorder, node_size = 20)

  expect_named(
    recorded$args,
    c("mapping", "data", "size", "col", "show.legend"),
    ignore.order = TRUE
  )
})

test_that("every packaged label geom that repels or places is node-aware", {
  geoms <- list(
    geom_dag_label_repel = geom_dag_label_repel,
    geom_dag_label_repel2 = geom_dag_label_repel2,
    geom_dag_text_repel = geom_dag_text_repel,
    geom_dag_text_repel2 = geom_dag_text_repel2,
    geom_dag_label_auto = geom_dag_label_auto,
    geom_dag_label_auto2 = geom_dag_label_auto2,
    geom_dag_text_auto = geom_dag_text_auto
  )
  for (name in names(geoms)) {
    expect_true(
      isTRUE(attr(geoms[[name]], "dag_node_aware")),
      info = name
    )
  }
})

test_that("geom_dag() still threads node_size to the repel label geoms", {
  repel_geoms <- list(
    geom_dag_label_repel = geom_dag_label_repel,
    geom_dag_label_repel2 = geom_dag_label_repel2,
    geom_dag_text_repel = geom_dag_text_repel,
    geom_dag_text_repel2 = geom_dag_text_repel2
  )
  for (name in names(repel_geoms)) {
    layers <- geom_dag(
      use_labels = TRUE,
      label_geom = repel_geoms[[name]],
      node_size = 20
    )
    label_item <- layers[[4]]
    expect_s3_class(label_item, "dag_layer")
    expect_equal(label_item$stat_params$node_size, 20, info = name)
  }
})

test_that("geom_dag() threads edge_cap to the auto label geom", {
  layers <- geom_dag(
    use_labels = TRUE,
    label_geom = geom_dag_label_auto,
    edge_cap = 12
  )
  label_item <- layers[[4]]
  expect_s3_class(label_item, "dag_layer")
  params <- c(label_item$stat_params, label_item$geom_params)
  expect_equal(params[["edge_cap"]], 12)
})

# Validation hardening --------------------------------------------------------

test_that("place_dag_labels() rejects a non-finite or negative gap", {
  labels <- data.frame(id = "a", x = 0, y = 0, width = 10, height = 5)
  nodes <- data.frame(x = 0, y = 0, radius = 3)
  bounds <- c(-30, -30, 30, 30)

  expect_error(
    place_dag_labels(labels, nodes, no_edges, bounds, gap = Inf),
    class = "ggdag_type_error"
  )
  expect_error(
    place_dag_labels(labels, nodes, no_edges, bounds, gap = NaN),
    class = "ggdag_type_error"
  )
  expect_error(
    place_dag_labels(labels, nodes, no_edges, bounds, gap = NA_real_),
    class = "ggdag_type_error"
  )
  expect_error(
    place_dag_labels(labels, nodes, no_edges, bounds, gap = -1),
    class = "ggdag_type_error"
  )

  # Zero clearance is a valid, if tight, request.
  expect_silent(place_dag_labels(labels, nodes, no_edges, bounds, gap = 0))
})

test_that("place_dag_labels() rejects weights = NULL", {
  labels <- data.frame(id = "a", x = 0, y = 0, width = 10, height = 5)
  nodes <- data.frame(x = 0, y = 0, radius = 3)
  bounds <- c(-30, -30, 30, 30)

  expect_error(
    place_dag_labels(labels, nodes, no_edges, bounds, weights = NULL),
    class = "ggdag_type_error"
  )
})

test_that("place_dag_labels() rejects non-finite coordinates", {
  labels <- data.frame(id = "a", x = 0, y = 0, width = 10, height = 5)
  nodes <- data.frame(x = 0, y = 0, radius = 3)
  bounds <- c(-30, -30, 30, 30)

  bad_labels <- labels
  bad_labels$x <- NA_real_
  expect_error(
    place_dag_labels(bad_labels, nodes, no_edges, bounds),
    class = "ggdag_type_error"
  )

  bad_labels <- labels
  bad_labels$y <- Inf
  expect_error(
    place_dag_labels(bad_labels, nodes, no_edges, bounds),
    class = "ggdag_type_error"
  )

  bad_nodes <- nodes
  bad_nodes$x <- Inf
  expect_error(
    place_dag_labels(labels, bad_nodes, no_edges, bounds),
    class = "ggdag_type_error"
  )

  bad_nodes <- nodes
  bad_nodes$y <- NaN
  expect_error(
    place_dag_labels(labels, bad_nodes, no_edges, bounds),
    class = "ggdag_type_error"
  )

  bad_edges <- data.frame(
    edge_id = c("e1", "e1", "e1"),
    x = c(0, 5, 10),
    y = c(0, NaN, 0)
  )
  expect_error(
    place_dag_labels(labels, nodes, bad_edges, bounds),
    class = "ggdag_type_error"
  )
})

# Determinism -----------------------------------------------------------------

test_that("rendering the same labelled DAG twice places labels identically", {
  skip_if_slow()
  p <- ggplot(labelled_triangle(), aes_dag()) +
    geom_dag_point() +
    geom_dag_edges_link() +
    geom_dag_label_auto(aes(label = label))

  withr::local_seed(4321)
  seed_before <- get(".Random.seed", envir = globalenv())

  first <- rendered_text_grobs(p)
  second <- rendered_text_grobs(p)

  expect_gt(nrow(first), 0)
  expect_equal(first, second)

  # Building and rendering the automatic labels never touches the RNG.
  expect_identical(get(".Random.seed", envir = globalenv()), seed_before)
})

# Visual baselines ------------------------------------------------------------

test_that("label-auto visuals: mediation triangle", {
  p <- ggdag(
    labelled_triangle(),
    use_labels = TRUE,
    label_geom = geom_dag_label_auto
  ) +
    theme_dag()
  expect_doppelganger("label-auto-mediation-triangle", p)
})

test_that("label-auto visuals: ten-node time-ordered DAG", {
  dag <- dagify(
    b ~ a,
    c ~ a,
    d ~ b,
    e ~ b + c,
    f ~ c,
    g ~ d + e,
    h ~ e + f,
    x ~ g,
    y ~ g + h + x,
    exposure = "x",
    outcome = "y",
    labels = c(
      a = "Genetics",
      b = "Diet",
      c = "Exercise",
      d = "Weight",
      e = "Blood pressure",
      f = "Cholesterol",
      g = "Medication",
      h = "Stress",
      x = "Treatment",
      y = "Outcome"
    )
  )
  p <- ggdag(dag, use_labels = TRUE, label_geom = geom_dag_label_auto) +
    theme_dag()
  expect_doppelganger("label-auto-time-ordered-ten-nodes", p)
})

test_that("label-auto visuals: labels avoid a drawn curved edge", {
  dag <- dagify(
    y ~ x + z,
    z ~ x,
    labels = c(x = "Exposure", y = "Outcome", z = "Mediator"),
    coords = list(x = c(x = 0, z = 1, y = 2), y = c(x = 0, z = 1, y = 0))
  ) |>
    tidy_dagitty() |>
    curve_edge("x", "y", 0.3)

  p <- ggdag(
    dag,
    edge_engine = "ggarrow",
    use_labels = TRUE,
    label_geom = geom_dag_label_auto
  ) +
    theme_dag()
  expect_doppelganger("label-auto-curved-edge", p)
})

test_that("label-auto visuals: text variant", {
  p <- ggdag(
    labelled_triangle(),
    use_labels = TRUE,
    label_geom = geom_dag_text_auto
  ) +
    theme_dag()
  expect_doppelganger("label-auto-text-variant", p)
})

test_that("label-auto visuals: dense DAG degrades without overlap chaos", {
  dag <- dagify(
    y ~ a + b + c + x,
    x ~ a + b,
    a ~ c,
    b ~ c,
    exposure = "x",
    outcome = "y",
    labels = c(
      a = "Alcohol consumption",
      b = "Body mass index",
      c = "Socioeconomic status",
      x = "Physical activity",
      y = "Cardiovascular disease"
    ),
    coords = list(
      x = c(c = 0, a = 1, b = 1, x = 2, y = 3),
      y = c(c = 0, a = 0.5, b = -0.5, x = 0, y = 0)
    )
  )
  p <- ggdag(dag, use_labels = TRUE, label_geom = geom_dag_label_auto) +
    theme_dag()
  expect_doppelganger("label-auto-dense-dag", p)
})

test_that("label-auto visuals: debug overlay draws the discovered obstacles", {
  withr::local_options(list(ggdag.debug_repel_points = TRUE))
  p <- ggdag(
    labelled_triangle(),
    use_labels = TRUE,
    label_geom = geom_dag_label_auto
  ) +
    theme_dag()
  expect_doppelganger("label-auto-debug-overlay", p)
})

test_that("label-auto visuals: faceted paths place labels per panel", {
  dag <- dagify(
    y ~ x + z,
    x ~ z,
    exposure = "x",
    outcome = "y",
    labels = c(x = "Exposure", y = "Outcome", z = "Confounder"),
    coords = list(x = c(x = 0, z = 1, y = 2), y = c(x = 0, z = 1, y = 0))
  )
  p <- ggdag_paths(dag, use_labels = TRUE, label_geom = geom_dag_label_auto)
  expect_doppelganger("label-auto-faceted-paths", p)
})

# Edge cases ------------------------------------------------------------------

test_that("a single labelled node renders", {
  skip_if_slow()
  dag <- tidy_dagitty(dagitty::dagitty("dag { x }")) |>
    dag_label(labels = c(x = "Lone node"))

  p <- ggplot(dag, aes_dag()) +
    geom_dag_point() +
    geom_dag_label_auto(aes(label = label))

  grobs <- rendered_text_grobs(p)
  expect_contains(grobs$label, "Lone node")
})

test_that("labels are placed around nodes drawn at size 0", {
  skip_if_slow()
  dag <- dagify(
    y ~ x + z,
    x ~ z,
    labels = c(x = "Exposure", y = "Outcome", z = "Confounder")
  )
  p <- ggplot(dag, aes_dag()) +
    geom_dag_edges() +
    geom_dag_point(size = 0) +
    geom_dag_label_auto() +
    theme_dag()

  grobs <- rendered_text_grobs(p)
  expect_contains(grobs$label, c("Exposure", "Outcome", "Confounder"))

  # each node is placed around as a disc of 1 mm, and the panel inset and the
  # reach, measured in node radii, are those of a 1 mm node
  skip_if_not_installed("ragg")
  inputs <- withCallingHandlers(
    perf_traced_render(p, c(5, 4), function(tree) NULL)$inputs,
    ggdag_label_unresolved_warning = function(cnd) rlang::cnd_muffle(cnd)
  )
  expect_identical(inputs$nodes$radius, c(1, 1, 1))
  expect_identical(inputs$reach, 1.5)
  expect_identical(inputs$bounds[1:2], c(0.5, 0.5))
})

test_that("place_dag_labels() rejects a node radius that is not positive", {
  labels <- data.frame(id = "a", x = 0, y = 0, width = 10, height = 5)
  bounds <- c(-30, -30, 30, 30)

  for (radius in list(0, c(3, 0, -1))) {
    nodes <- data.frame(x = seq_along(radius) * 5, y = 0, radius = radius)
    expect_error(
      place_dag_labels(labels, nodes, no_edges, bounds),
      class = "ggdag_type_error"
    )
  }
})

test_that("use_labels with no label column is a silent no-op for the auto geom", {
  dag <- dagify(y ~ x)
  p <- ggdag(dag, use_labels = TRUE, label_geom = geom_dag_label_auto)
  expect_no_condition(ggplot2::ggplot_build(p))
})

# Orthogonal channels ---------------------------------------------------------
#
# Under `edge_route = "orthogonal"` every directed edge is drawn as
# axis-aligned runs, so a long channel is an obstacle along its whole length
# and a label box must keep off it. The measurements below are the
# measured-hit machinery of test-label-placement-quality.R, copied so this
# file owns what it asserts: the plot is drawn on an off-screen ragg device at
# 150 dpi, the grob tree is forced, and the label boxes and the drawn paths
# are read back in millimetres. A hit is drawn ink within the engine's own
# margins of a box: 1 mm for an edge stroke and 2 mm over the last 5 mm of a
# path, the arrowhead zone, once the path has been resected by the edge cap
# at both ends.

orthogonal_dense_dag <- function() {
  dagify(
    y ~ a + b + c + x,
    x ~ a + b,
    a ~ c,
    b ~ c,
    exposure = "x",
    outcome = "y",
    labels = c(
      a = "Alcohol consumption",
      b = "Body mass index",
      c = "Socioeconomic status",
      x = "Physical activity",
      y = "Cardiovascular disease"
    ),
    coords = list(
      x = c(c = 0, a = 1, b = 1, x = 2, y = 3),
      y = c(c = 0, a = 0.5, b = -0.5, x = 0, y = 0)
    )
  )
}

orthogonal_saturated_dag <- function() {
  dag_saturate(dagify(
    b ~ a,
    c ~ a,
    d ~ b,
    e ~ b + c,
    f ~ c,
    g ~ d + e,
    h ~ e + f,
    x ~ g,
    y ~ g + h + x,
    exposure = "x",
    outcome = "y",
    labels = c(
      a = "Genetics",
      b = "Diet",
      c = "Exercise",
      d = "Weight",
      e = "Blood pressure",
      f = "Cholesterol",
      g = "Medication",
      h = "Stress",
      x = "Treatment",
      y = "Outcome"
    )
  ))
}

# Draw the labelled `dag` under the ggarrow engine with orthogonal routing at
# `size` inches and measure its one panel.
orthogonal_scene <- function(dag, size) {
  withr::local_options(list(
    ggdag.edge_engine = "ggarrow",
    ggdag.edge_route = "orthogonal"
  ))
  plot <- ggdag(dag, use_labels = TRUE, label_geom = geom_dag_label_auto) +
    theme_dag()

  file <- tempfile(fileext = ".png")
  open_test_ragg(file, size[[1]], size[[2]], res = 150)
  on.exit(
    {
      grDevices::dev.off()
      unlink(file)
    },
    add = TRUE
  )

  gtable <- ggplot2::ggplot_gtable(ggplot2::ggplot_build(plot))
  grid::grid.newpage()
  grid::grid.draw(gtable)
  grid::grid.force()

  pattern <- "dag_labels_auto|arrow_path|curve_arrow"
  paths <- grid::grid.grep(pattern, grep = TRUE, global = TRUE)
  paths <- vapply(paths, as.character, character(1))
  paths <- paths[grepl("^layout::panel", paths)]
  paths <- paths[grepl(pattern, sub(".*::", "", paths))]
  viewport <- strsplit(paths[[1]], "::", fixed = TRUE)[[1]][[2]]
  grid::seekViewport(viewport)
  # the viewport is left before the device is closed: once it is closed,
  # grid would open the default device to leave it, which writes Rplots.pdf
  on.exit(grid::upViewport(0), add = TRUE, after = FALSE)
  panel_width <- grid::convertWidth(grid::unit(1, "npc"), "mm", TRUE)
  panel_height <- grid::convertHeight(grid::unit(1, "npc"), "mm", TRUE)

  tree <- grid::grid.get(paths[grepl("dag_labels_auto", paths)][[1]])
  edge_grobs <- lapply(paths[!grepl("dag_labels_auto", paths)], grid::grid.get)

  list(
    tree = tree,
    labels = orthogonal_label_table(tree, panel_width, panel_height),
    drawn = unlist(
      lapply(edge_grobs, orthogonal_drawn_paths),
      recursive = FALSE
    ),
    cap = tree$params$edge_cap
  )
}

# The drawn paths of one edge grob, in millimetres of the current viewport.
orthogonal_drawn_paths <- function(grob) {
  if (inherits(grob, "arrow_path")) {
    ids <- grob$id_rle
    ids <- if (inherits(ids, "rle")) {
      inverse.rle(ids)
    } else {
      fields <- unclass(ids)
      rep(fields$group, fields$length)
    }
    points <- data.frame(
      x = grid::convertX(grob$x, "mm", TRUE),
      y = grid::convertY(grob$y, "mm", TRUE)
    )
    return(unname(split(points, factor(ids, levels = unique(ids)))))
  }

  curve <- grob$curve
  if (is.null(curve) || length(curve$x1) == 0) {
    return(list())
  }
  x1 <- grid::convertX(curve$x1, "mm", TRUE)
  y1 <- grid::convertY(curve$y1, "mm", TRUE)
  x2 <- grid::convertX(curve$x2, "mm", TRUE)
  y2 <- grid::convertY(curve$y2, "mm", TRUE)
  lapply(seq_along(x1), function(i) {
    if (curve$curvature == 0) {
      return(data.frame(x = c(x1[i], x2[i]), y = c(y1[i], y2[i])))
    }
    sample_curved_edge(x1[i], y1[i], x2[i], y2[i], curve$curvature, n = 50)
  })
}

# One row per label of a forced `dag_labels_auto` gTree: the text and the box
# in millimetres.
orthogonal_label_table <- function(tree, panel_width, panel_height) {
  children <- tree$children
  names <- vapply(children, function(child) child$name %||% "", character(1))
  boxes <- unname(children[grepl("roundrect", names)])
  texts <- unname(children[grepl("text", names)])
  stopifnot(length(boxes) == length(texts))

  rows <- lapply(seq_along(boxes), function(i) {
    box <- boxes[[i]]
    center_x <- grid::convertX(box$vp$x, "mm", TRUE)
    center_y <- grid::convertY(box$vp$y, "mm", TRUE)
    width <- grid::convertWidth(box$vp$width, "mm", TRUE)
    height <- grid::convertHeight(box$vp$height, "mm", TRUE)
    data.frame(
      label = as.character(texts[[i]]$label),
      xmin = center_x - width / 2,
      xmax = center_x + width / 2,
      ymin = center_y - height / 2,
      ymax = center_y + height / 2,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

# The polyline resampled every `spacing` millimetres.
orthogonal_densify <- function(path, spacing = 0.5) {
  x <- path$x
  y <- path$y
  dense_x <- x[[1]]
  dense_y <- y[[1]]
  for (i in seq_len(length(x) - 1)) {
    dx <- x[[i + 1]] - x[[i]]
    dy <- y[[i + 1]] - y[[i]]
    steps <- max(1, ceiling(sqrt(dx^2 + dy^2) / spacing))
    fraction <- seq_len(steps) / steps
    dense_x <- c(dense_x, x[[i]] + fraction * dx)
    dense_y <- c(dense_y, y[[i]] + fraction * dy)
  }
  data.frame(x = dense_x, y = dense_y)
}

# Every drawn path as visible ink: resected by `cap` millimetres at each end,
# resampled every half millimetre, with the points of the last 5 mm flagged
# as the arrowhead zone.
orthogonal_ink <- function(scene) {
  head_length <- 5
  lapply(scene$drawn, function(path) {
    dense <- orthogonal_densify(path)
    last <- nrow(dense)
    to_ends <- pmin(
      sqrt((dense$x - dense$x[[1]])^2 + (dense$y - dense$y[[1]])^2),
      sqrt((dense$x - dense$x[[last]])^2 + (dense$y - dense$y[[last]])^2)
    )
    dense <- dense[to_ends > scene$cap, , drop = FALSE]
    last <- nrow(dense)
    if (last == 0) {
      dense$head <- logical()
      return(dense)
    }
    to_end <- sqrt(
      (dense$x - dense$x[[last]])^2 + (dense$y - dense$y[[last]])^2
    )
    dense$head <- to_end <= head_length
    dense
  })
}

# The labels whose boxes drawn ink comes within the engine's margins of.
orthogonal_hit_labels <- function(scene) {
  ink <- orthogonal_ink(scene)
  labels <- scene$labels
  hit <- vapply(
    seq_len(nrow(labels)),
    function(i) {
      for (path in ink) {
        if (nrow(path) == 0) {
          next
        }
        distance <- rect_point_dist(
          labels$xmin[i],
          labels$ymin[i],
          labels$xmax[i],
          labels$ymax[i],
          path$x,
          path$y
        )
        margin <- ifelse(
          path$head,
          label_arrow_clearance,
          label_edge_clearance
        )
        if (any(distance < margin)) {
          return(TRUE)
        }
      }
      FALSE
    },
    logical(1)
  )
  labels$label[hit]
}

test_that("orthogonal channels: no box on a channel of the dense DAG", {
  skip_if_slow()
  skip_if_not_installed("ragg")

  for (size in list(c(7, 5), c(10, 6))) {
    scene <- orthogonal_scene(orthogonal_dense_dag(), size)
    key <- paste0(size[[1]], "x", size[[2]])
    expect_identical(
      orthogonal_hit_labels(scene),
      character(0),
      label = paste("dense orthogonal", key, "boxes on channels")
    )
    expect_identical(
      scene$tree$unresolved,
      character(0),
      label = paste("dense orthogonal", key, "unresolved")
    )
  }
})

test_that("orthogonal channels: the saturated DAG keeps off them where it can", {
  skip_if_slow()
  skip_if_not_installed("ragg")
  skip_unless_reference_label_font()

  # The saturated ten-node DAG draws 41 channels. At both 10 x 6 and 7 x 5
  # inches every box finds an admissible spot, so no box sits on a channel and
  # the engine reports nothing unresolved at either size. The tighter panel is
  # the demanding one: the boxes crowd closer together there, and the engine
  # still keeps all of them clear of the ink. The engine routes the channels
  # itself, with the routed layer's node names, so what it keeps off is what
  # the reader sees.
  scene <- orthogonal_scene(orthogonal_saturated_dag(), c(10, 6))
  expect_identical(orthogonal_hit_labels(scene), character(0))
  expect_identical(scene$tree$unresolved, character(0))

  scene <- orthogonal_scene(orthogonal_saturated_dag(), c(7, 5))
  expect_identical(orthogonal_hit_labels(scene), character(0))
  expect_identical(scene$tree$unresolved, character(0))
})

# Wrapped labels ---------------------------------------------------------------
#
# `wrap` on `geom_dag_label_auto()` and `geom_dag_text_auto()` is a width in
# characters. The label text is wrapped with `strwrap()` before the boxes are
# measured, so the wrapped text is what the engine places and what the reader
# sees, and a word longer than the width is left whole. The default, `NULL`,
# and `NA` wrap nothing. `label_wrap` on `geom_dag()` and `ggdag()` threads
# the same value to the label geoms tagged for it.
#
# The measurements below read the drawn boxes off a forced grob tree on an
# off-screen ragg device at 150 dpi, in the millimetres the engine works in,
# while the device is still open. Rows are keyed by their text with the line
# breaks taken back out, so a wrapped box and its unwrapped counterpart line
# up whichever way round the drawn text carries them.

# Two nodes whose labels are longer than ten characters and break in two:
# `strwrap("Physical activity", 10)` gives "Physical" and "activity".
wrappable_dag <- function() {
  dagify(
    y ~ x,
    labels = c(x = "Physical activity", y = "Cardiovascular disease"),
    coords = list(x = c(x = 0, y = 1), y = c(x = 0, y = 0))
  )
}

# The boxes `plot` draws, one row per label, sorted by key.
wrap_boxes <- function(plot, size = c(7, 5)) {
  file <- tempfile(fileext = ".png")
  open_test_ragg(file, size[[1]], size[[2]], res = 150)
  on.exit(
    {
      grDevices::dev.off()
      unlink(file)
    },
    add = TRUE
  )

  gtable <- ggplot2::ggplot_gtable(ggplot2::ggplot_build(plot))
  grid::grid.newpage()
  forced <- grid::forceGrob(gtable)
  tree <- grid::getGrob(forced, "dag_labels_auto", grep = TRUE, global = TRUE)

  names <- vapply(
    tree$children,
    function(child) child$name %||% "",
    character(1)
  )
  boxes <- unname(tree$children[grepl("roundrect", names)])
  texts <- unname(tree$children[grepl("text", names)])

  rows <- do.call(
    rbind,
    lapply(seq_along(boxes), function(i) {
      text <- as.character(texts[[i]]$label)
      data.frame(
        key = gsub("\n", " ", text, fixed = TRUE),
        text = text,
        width = grid::convertWidth(boxes[[i]]$vp$width, "mm", TRUE),
        height = grid::convertHeight(boxes[[i]]$vp$height, "mm", TRUE),
        stringsAsFactors = FALSE
      )
    })
  )
  rows <- rows[order(rows$key), , drop = FALSE]
  rownames(rows) <- NULL
  rows
}

# The wrappable two-node scene, with whatever the auto label geom is given.
wrappable_boxes <- function(...) {
  plot <- ggplot(wrappable_dag(), aes_dag()) +
    geom_dag_point() +
    geom_dag_edges() +
    geom_dag_label_auto(aes(label = label), ...) +
    theme_dag()
  wrap_boxes(plot)
}

test_that("wrap breaks a label wider than the width onto another line", {
  skip_if_slow()
  skip_if_not_installed("ragg")

  wrapped <- wrappable_boxes(wrap = 10)

  expect_identical(
    wrapped$text,
    c("Cardiovascular\ndisease", "Physical\nactivity")
  )
})

test_that("a word longer than the wrap width is left whole", {
  skip_if_slow()
  skip_if_not_installed("ragg")

  # `strwrap()` never breaks a word, so a width narrower than every word puts
  # each word on a line of its own and leaves the words as they are.
  wrapped <- wrappable_boxes(wrap = 3)

  expect_identical(
    wrapped$text,
    c("Cardiovascular\ndisease", "Physical\nactivity")
  )
})

test_that("wrap narrows and heightens the measured box", {
  skip_if_slow()
  skip_if_not_installed("ragg")

  # The boxes are measured after wrapping, so the placement the engine works
  # with is the placement of what is drawn.
  plain <- wrappable_boxes()
  wrapped <- wrappable_boxes(wrap = 10)

  expect_identical(wrapped$key, plain$key)
  expect_true(all(wrapped$width < plain$width))
  expect_true(all(wrapped$height > plain$height))
})

test_that("wrap = NULL and wrap = NA leave the label alone", {
  skip_if_slow()
  skip_if_not_installed("ragg")

  plain <- wrappable_boxes()

  expect_equal(wrappable_boxes(wrap = NULL), plain)
  expect_equal(wrappable_boxes(wrap = NA), plain)
})

test_that("the text variant wraps too", {
  skip_if_slow()
  skip_if_not_installed("ragg")

  plot <- ggplot(wrappable_dag(), aes_dag()) +
    geom_dag_point() +
    geom_dag_edges() +
    geom_dag_text_auto(aes(label = label), wrap = 10) +
    theme_dag()

  drawn <- rendered_text_grobs(plot)
  expect_true(all(grepl("\n", drawn$label, fixed = TRUE)))
})

test_that("label_wrap reaches the auto label geom through geom_dag()", {
  layers <- geom_dag(
    use_labels = TRUE,
    label_geom = geom_dag_label_auto,
    label_wrap = 12
  )
  label_item <- layers[[4]]
  expect_s3_class(label_item, "dag_layer")
  params <- c(label_item$stat_params, label_item$geom_params)
  expect_equal(params[["wrap"]], 12)
})

test_that("label_wrap reaches the auto label geom through ggdag()", {
  plot <- ggdag(
    wrappable_dag(),
    use_labels = TRUE,
    label_geom = geom_dag_label_auto,
    label_wrap = 12
  )
  index <- auto_layer_index(plot)
  expect_length(index, 1)
  layer <- plot$layers[[index]]
  params <- c(layer$stat_params, layer$geom_params)
  expect_equal(params[["wrap"]], 12)
})

test_that("a custom function tagged for wrap gets label_wrap", {
  recorded <- new.env(parent = emptyenv())
  recorder <- function(...) {
    recorded$args <- rlang::list2(...)
    NULL
  }
  aware <- dag_node_aware(recorder, extra = "wrap")

  geom_dag(use_labels = TRUE, label_geom = aware, label_wrap = 12)

  expect_equal(recorded$args$wrap, 12)
})

test_that("a label geom not tagged for wrap is not handed one", {
  # The repel label geoms have no wrapping of their own, so the parameter
  # stops at the tag.
  recorded <- new.env(parent = emptyenv())
  recorder <- function(...) {
    recorded$args <- rlang::list2(...)
    NULL
  }
  aware <- dag_node_aware(recorder)

  geom_dag(use_labels = TRUE, label_geom = aware, label_wrap = 12)

  expect_false("wrap" %in% names(recorded$args))

  layers <- geom_dag(
    use_labels = TRUE,
    label_geom = geom_dag_label_repel,
    label_wrap = 12
  )
  label_item <- layers[[4]]
  params <- c(label_item$stat_params, label_item$geom_params)
  expect_false("wrap" %in% names(params))
})

test_that("label-auto visuals: labels wrapped at ten characters", {
  skip_if_not_installed("ragg")

  # The ten-node scene of `helper-label-perf.R`, the same DAG the baseline
  # above draws. Only "Blood pressure" is a label of more than ten characters
  # with a space to break at, so the predicate is that no box grew and that
  # the one that can wrap did: a baseline recorded from a plot that ignored
  # `wrap` would pin the unwrapped picture, so the measurement runs first and
  # fails the block before the snapshot is taken.
  plain <- wrap_boxes(
    ggdag(
      perf_ten_node_dag(),
      use_labels = TRUE,
      label_geom = geom_dag_label_auto
    ) +
      theme_dag()
  )
  wrapped <- wrap_boxes(
    ggdag(
      perf_ten_node_dag(),
      use_labels = TRUE,
      label_geom = geom_dag_label_auto,
      label_wrap = 10
    ) +
      theme_dag()
  )
  stopifnot(
    "the wrapped scene draws the same labels" = identical(
      wrapped$key,
      plain$key
    ),
    "no wrapped box is wider than its unwrapped box" = all(
      wrapped$width <= plain$width + 1e-6
    ),
    "the label with a break in it wraps to a narrower box" = any(
      wrapped$width < plain$width - 1e-6
    )
  )

  p <- ggdag(
    perf_ten_node_dag(),
    use_labels = TRUE,
    label_geom = geom_dag_label_auto,
    label_wrap = 10
  ) +
    theme_dag()
  expect_doppelganger("label-auto-wrapped-ten-nodes", p)
})

# Three labels, two of them broken where the author wanted the break and one
# long enough that the width has to break it: `strwrap("Socioeconomic
# status", 20)` gives "Socioeconomic" and "status".
hand_broken_dag <- function() {
  dagify(
    y ~ x + z,
    x ~ z,
    labels = c(
      x = "Air\npollution",
      y = "Cardiovascular\ndisease",
      z = "Socioeconomic status"
    ),
    coords = list(x = c(x = 0, z = 1, y = 2), y = c(x = 0, z = 1, y = 0))
  )
}

test_that("label-auto visuals: a hand-written line break survives wrap", {
  skip_if_not_installed("ragg")

  p <- ggdag(
    hand_broken_dag(),
    use_labels = TRUE,
    label_geom = geom_dag_label_auto,
    label_wrap = 20
  ) +
    theme_dag()

  # A baseline taken from a picture that had joined the author's lines would
  # pin the defect, so the drawn text is read first: the break the author
  # wrote is drawn where they wrote it, and a label too long for the width is
  # still broken.
  drawn <- wrap_boxes(p)
  stopifnot(
    "the hand-written break is drawn where it was written" = identical(
      drawn$text[drawn$key == "Air pollution"],
      "Air\npollution"
    ),
    "a label longer than the width is still wrapped" = identical(
      drawn$text[drawn$key == "Socioeconomic status"],
      "Socioeconomic\nstatus"
    )
  )

  expect_doppelganger("label-auto-hand-broken-labels", p)
})

# Constructor validation ------------------------------------------------------
#
# `wrap` and `min.segment.length` are read at draw time, deep inside the
# placement engine, so a value the engine cannot use has to be caught where the
# user wrote it. The blocks below pin the accepted forms of each and the text
# of the refusal, and the wrapping block pins that a label the user broke by
# hand keeps the breaks they wrote.

test_that("wrap_label_text() keeps hand-written line breaks", {
  expect_identical(wrap_label_text("Air\npollution", 20), "Air\npollution")
  expect_identical(
    wrap_label_text("Blood pressure\nmedication use", 10),
    "Blood\npressure\nmedication\nuse"
  )
  expect_identical(wrap_label_text("a\n\nb", 10), "a\n\nb")
})

test_that("wrap_label_text() is the identity for NULL and NA widths", {
  labels <- c("Air\npollution", "Cardiovascular disease")
  expect_identical(wrap_label_text(labels, NULL), labels)
  expect_identical(wrap_label_text(labels, NA), labels)
})

test_that("the auto geoms reject a wrap that is not a character count", {
  bad <- list("abc", 0, -2, 2.5, c(10, 3))
  for (value in bad) {
    expect_error(
      geom_dag_label_auto(ggplot2::aes(label = label), wrap = value),
      class = "ggdag_type_error"
    )
    expect_error(
      geom_dag_text_auto(ggplot2::aes(label = label), wrap = value),
      class = "ggdag_type_error"
    )
  }
})

test_that("the auto geoms accept every width a label can wrap to", {
  good <- list(NULL, NA, 12L, 12)
  for (value in good) {
    expect_s3_class(
      geom_dag_label_auto(ggplot2::aes(label = label), wrap = value),
      "dag_layer"
    )
    expect_s3_class(
      geom_dag_text_auto(ggplot2::aes(label = label), wrap = value),
      "dag_layer"
    )
  }
})

test_that("the auto geoms reject a min.segment.length that is not a distance", {
  skip_if_slow()
  bad <- list(
    "abc",
    -1,
    0,
    c(1, 2),
    NA,
    grid::unit(0, "lines"),
    grid::unit(NA, "mm")
  )
  for (value in bad) {
    expect_error(
      geom_dag_label_auto(
        ggplot2::aes(label = label),
        min.segment.length = value
      ),
      class = "ggdag_type_error"
    )
    expect_error(
      geom_dag_text_auto(
        ggplot2::aes(label = label),
        min.segment.length = value
      ),
      class = "ggdag_type_error"
    )
  }
})

# The ten-node scene of `helper-label-perf.R` at 7 x 5, read back through the
# forced grob tree the same way `perf_scene_placement()` reads it.
leader_scene_placement <- function(...) {
  plot <- ggplot(perf_ten_node_dag(), aes_dag()) +
    geom_dag_point() +
    geom_dag_edges_link() +
    geom_dag_label_auto(ggplot2::aes(label = label), ...) +
    theme_dag()
  perf_measure_render(plot, c(7, 5), perf_placement)
}

test_that("min.segment.length in grid units places the labels as mm do", {
  skip_if_slow()
  skip_if_not_installed("ragg")

  in_mm <- leader_scene_placement(min.segment.length = 5)
  in_units <- leader_scene_placement(min.segment.length = grid::unit(5, "mm"))

  expect_equal(in_units$boxes, in_mm$boxes)
  expect_equal(in_units$leaders, in_mm$leaders)
})

test_that("a min.segment.length in lines draws no more leaders than 5 mm", {
  skip_if_slow()
  skip_if_not_installed("ragg")

  # A line is wider than 5 mm at the default text size, so raising the
  # threshold can only take leaders away.
  in_mm <- leader_scene_placement(min.segment.length = 5)
  in_lines <- leader_scene_placement(
    min.segment.length = grid::unit(2, "lines")
  )

  expect_lte(nrow(in_lines$leaders), nrow(in_mm$leaders))
})

# The label mapping ------------------------------------------------------------
#
# `geom_dag(use_labels = TRUE)` maps `label` whether or not the DAG carries
# labels, so the automatic label layer treats that one mapping as nothing to
# place. Any other mapping is the user's own and is evaluated by ggplot2, which
# is what names a column that does not exist.

test_that("a mistyped label mapping is an error on a labelled DAG", {
  skip_if_slow()
  dag <- labelled_triangle()

  typos <- list(
    ggplot2::aes(label = labell),
    ggplot2::aes(label = .data$labell),
    ggplot2::aes(label = paste(name, labell))
  )

  for (mapping in typos) {
    p <- ggplot(dag, aes_dag()) +
      geom_dag_point() +
      geom_dag_label_auto(mapping)
    expect_error(ggplot2::ggplot_build(p), "labell")
  }
})

test_that("use_labels with no label column is still a silent no-op", {
  skip_if_slow()
  dag <- dagify(y ~ x)

  p <- ggdag(dag, use_labels = TRUE, label_geom = geom_dag_label_auto)
  expect_no_condition(ggplot2::ggplot_build(p))

  direct <- ggplot(dag, aes_dag()) +
    geom_dag_point() +
    geom_dag_label_auto(ggplot2::aes(label = label))
  expect_no_condition(ggplot2::ggplot_build(direct))
  expect_length(auto_layer_index(direct), 0)
})

test_that("the auto geoms name the argument they refuse", {
  expect_ggdag_error(
    geom_dag_label_auto(ggplot2::aes(label = label), wrap = 2.5)
  )
  expect_ggdag_error(
    geom_dag_text_auto(ggplot2::aes(label = label), wrap = 2.5)
  )
  expect_ggdag_error(
    geom_dag_label_auto(ggplot2::aes(label = label), min.segment.length = -1)
  )
  expect_ggdag_error(
    geom_dag_text_auto(ggplot2::aes(label = label), min.segment.length = -1)
  )
})

# The default label mapping ----------------------------------------------------
#
# `geom_dag_text()` and `geom_dag_label()` draw node names when nothing else
# maps `label`, an `add_default_label_mapping()` fallback injected when the
# layer joins the plot. The automatic label geoms are the same kind of layer
# and take a fallback of their own, so a plot that adds one without a mapping
# draws something rather than nothing at all. Theirs is a chain: a mapping the
# user wrote, then the DAG's labels, then the node names. The node names are
# reached only when the DAG carries no labels at all, since drawing a DAG's
# labels is what these geoms are for.

# The expression an automatic label layer maps `label` to, or NULL when it
# maps none of its own.
auto_label_mapping_expr <- function(plot) {
  index <- auto_layer_index(plot)
  expect_length(index, 1)
  mapping <- plot$layers[[index]]$mapping$label
  if (is.null(mapping)) {
    return(NULL)
  }
  rlang::quo_get_expr(mapping)
}

# The text the automatic label layer of `plot` places, one entry per label.
auto_drawn_labels <- function(plot) {
  built <- auto_stat_data(plot)
  built$label[built$ggdag_role == "label"]
}

# The expression the non-automatic sibling `layer` maps `label` to.
sibling_label_expr <- function(layer) {
  plot <- ggplot(labelled_triangle(), aes_dag()) + layer
  rlang::quo_get_expr(plot$layers[[1]]$mapping$label)
}

test_that("the automatic label geoms fall back to a labelled DAG's labels", {
  skip_if_slow()
  labels <- c("Exposure", "Mediator", "Outcome")

  for (label_geom in list(
    geom_dag_label_auto,
    geom_dag_label_auto2,
    geom_dag_text_auto
  )) {
    plot <- ggplot(labelled_triangle(), aes_dag()) +
      geom_dag_point() +
      label_geom()

    expect_identical(auto_label_mapping_expr(plot), quote(.data$label))
    expect_setequal(auto_drawn_labels(plot), labels)
  }
})

test_that("the non-automatic label geoms still fall back to node names", {
  expect_identical(sibling_label_expr(geom_dag_label()), quote(.data$name))
  expect_identical(sibling_label_expr(geom_dag_text()), quote(.data$name))
})

test_that("a label column of blanks falls back to node names", {
  skip_if_slow()
  for (blank in list(NA_character_, "")) {
    node_data <- pull_dag_data(tidy_dagitty(labelled_triangle()))
    node_data$label <- blank

    for (label_geom in list(
      geom_dag_label_auto,
      geom_dag_label_auto2,
      geom_dag_text_auto
    )) {
      plot <- ggplot(node_data, aes_dag()) +
        geom_dag_point() +
        label_geom()

      expect_identical(auto_label_mapping_expr(plot), quote(.data$name))
      expect_setequal(auto_drawn_labels(plot), c("x", "m", "y"))
    }
  }
})

test_that("a partly labelled DAG falls back to the labels it carries", {
  skip_if_slow()
  for (label_geom in list(
    geom_dag_label_auto,
    geom_dag_label_auto2,
    geom_dag_text_auto
  )) {
    plot <- ggplot(partially_labelled_dag(), aes_dag()) +
      geom_dag_point() +
      label_geom()

    expect_identical(auto_label_mapping_expr(plot), quote(.data$label))
    expect_setequal(auto_drawn_labels(plot), c("Exposure", "Outcome"))
  }
})

test_that("a plot-level label mapping wins over the automatic default", {
  skip_if_slow()
  labels <- c("Exposure", "Mediator", "Outcome")

  for (label_geom in list(
    geom_dag_label_auto,
    geom_dag_label_auto2,
    geom_dag_text_auto
  )) {
    plot <- ggplot(labelled_triangle(), aes_dag(label = label)) +
      geom_dag_point() +
      label_geom()

    # an inherited plot mapping counts as the layer's, so nothing is injected
    expect_null(auto_label_mapping_expr(plot))
    expect_setequal(auto_drawn_labels(plot), labels)
  }
})

test_that("a layer-level label mapping wins over the automatic default", {
  skip_if_slow()
  labels <- c("Exposure", "Mediator", "Outcome")

  for (label_geom in list(
    geom_dag_label_auto,
    geom_dag_label_auto2,
    geom_dag_text_auto
  )) {
    plot <- ggplot(labelled_triangle(), aes_dag()) +
      geom_dag_point() +
      label_geom(ggplot2::aes(label = label))

    expect_identical(auto_label_mapping_expr(plot), quote(label))
    expect_setequal(auto_drawn_labels(plot), labels)
  }

  # a layer mapping also beats a plot mapping of its own
  for (label_geom in list(
    geom_dag_label_auto,
    geom_dag_label_auto2,
    geom_dag_text_auto
  )) {
    plot <- ggplot(labelled_triangle(), aes_dag(label = label)) +
      geom_dag_point() +
      label_geom(ggplot2::aes(label = name))

    expect_setequal(auto_drawn_labels(plot), c("x", "m", "y"))
  }
})

# A plot with no `x` on it, which the default `label` mapping cannot supply.
plot_without_x <- function(label_geom) {
  node_data <- pull_dag_data(tidy_dagitty(labelled_triangle()))
  ggplot(node_data, ggplot2::aes(y = y, xend = xend, yend = yend)) +
    label_geom()
}

test_that("geom_dag_label_auto() reports a missing x aesthetic", {
  plot <- plot_without_x(geom_dag_label_auto)

  expect_error(ggplot2::ggplot_build(plot), class = "ggdag_missing_error")
  expect_ggdag_error(ggplot2::ggplot_build(plot))
})

test_that("geom_dag_label_auto2() reports a missing x aesthetic", {
  plot <- plot_without_x(geom_dag_label_auto2)

  expect_error(ggplot2::ggplot_build(plot), class = "ggdag_missing_error")
})

test_that("geom_dag_text_auto() reports a missing x aesthetic", {
  plot <- plot_without_x(geom_dag_text_auto)

  expect_error(ggplot2::ggplot_build(plot), class = "ggdag_missing_error")
  expect_ggdag_error(ggplot2::ggplot_build(plot))
})

# The reported shape of the defect: node data drawn as a plain data frame with
# the DAG aesthetics mapped by hand, and an automatic label geom added with no
# mapping of its own. The fallback chain runs there too.
test_that("the automatic label geoms draw on hand-mapped node data", {
  skip_if_slow()
  node_data <- pull_dag_data(tidy_dagitty(labelled_triangle()))

  for (label_geom in list(
    geom_dag_label_auto,
    geom_dag_label_auto2,
    geom_dag_text_auto
  )) {
    plot <- ggplot(
      node_data,
      ggplot2::aes(x = x, y = y, xend = xend, yend = yend)
    ) +
      geom_dag_point() +
      label_geom()

    expect_identical(auto_label_mapping_expr(plot), quote(.data$label))
    expect_setequal(
      auto_drawn_labels(plot),
      c("Exposure", "Mediator", "Outcome")
    )
  }
})

# A DAG carrying no labels has no `label` column to fall back to, and the
# non-automatic siblings draw the node names there. The automatic geoms do the
# same rather than drawing nothing.
test_that("the automatic label geoms fall back to names on an unlabelled DAG", {
  skip_if_slow()
  unlabelled <- dagify(
    y ~ m + x,
    m ~ x,
    coords = list(x = c(x = 0, m = 1, y = 2), y = c(x = 0, m = 1, y = 0))
  )

  for (label_geom in list(
    geom_dag_label_auto,
    geom_dag_label_auto2,
    geom_dag_text_auto
  )) {
    plot <- ggplot(unlabelled, aes_dag()) +
      geom_dag_point() +
      label_geom()

    expect_identical(auto_label_mapping_expr(plot), quote(.data$name))
    expect_setequal(auto_drawn_labels(plot), c("x", "m", "y"))
  }
})

# The pictures the fallback makes. A layer added with no mapping of its own
# used to draw nothing at all, so both of these are new baselines rather than
# changed ones.
test_that("label-auto visuals: a labelled DAG's own labels by default", {
  p <- ggplot(labelled_triangle(), aes_dag()) +
    geom_dag_point() +
    geom_dag_edges() +
    geom_dag_label_auto() +
    theme_dag()
  expect_doppelganger("label-auto-default-labels", p)
})

test_that("label-auto visuals: node names when the DAG has no labels", {
  unlabelled <- dagify(
    y ~ m + x,
    m ~ x,
    coords = list(x = c(x = 0, m = 1, y = 2), y = c(x = 0, m = 1, y = 0))
  )

  p <- ggplot(unlabelled, aes_dag()) +
    geom_dag_point() +
    geom_dag_edges() +
    geom_dag_label_auto() +
    theme_dag()
  expect_doppelganger("label-auto-default-unlabelled-names", p)
})
