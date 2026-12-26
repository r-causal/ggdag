# a stable, printable summary of a DAG's edges, so a comparison that fails
# reports the edges rather than a wall of tibble columns
directed_edge_signature <- function(.tdy_dag) {
  dag_data <- pull_dag_data(.tdy_dag)
  edge_rows <- dag_data[!is.na(dag_data$to), , drop = FALSE]
  sort(paste(edge_rows$name, as.character(edge_rows$direction), edge_rows$to))
}

node_coords <- function(.tdy_dag, .name) {
  dag_data <- pull_dag_data(.tdy_dag)
  node_rows <- dag_data[dag_data$name == .name, c("x", "y")]
  unique(node_rows)
}

test_that("dag_saturate() keeps an edge-free node out of the saturation", {
  skip_if_slow()
  withr::local_seed(1234)
  dag <- dagitty::dagitty("dag{x -> y; z}")

  expect_no_message(expect_no_warning(saturated <- dag_saturate(dag)))

  # no node loss, in the data or in the recompiled DAG
  expect_setequal(unique(pull_dag_data(saturated)$name), c("x", "y", "z"))
  expect_setequal(names(pull_dag(saturated)), c("x", "y", "z"))

  # z has no directed edges, so its time position cannot be inferred and it
  # takes no part in the saturation: the only edge is the input's own
  expect_identical(directed_edge_signature(saturated), "x -> y")

  # z stays in the DAG as a node-only row
  z_rows <- dplyr::filter(pull_dag_data(saturated), name == "z")
  expect_true(nrow(z_rows) >= 1)
  expect_true(all(is.na(z_rows$to)))

  # the result is deterministic
  expect_identical(
    pull_dag_data(dag_saturate(dagitty::dagitty("dag{x -> y; z}"))),
    pull_dag_data(dag_saturate(dagitty::dagitty("dag{x -> y; z}")))
  )
})

test_that("dag_saturate() adds no edges among only edge-free nodes", {
  withr::local_seed(1234)
  dag <- dagitty::dagitty("dag{x z w}")

  expect_no_message(expect_no_warning(saturated <- dag_saturate(dag)))

  expect_setequal(unique(pull_dag_data(saturated)$name), c("x", "z", "w"))
  expect_setequal(names(pull_dag(saturated)), c("x", "z", "w"))
  expect_identical(directed_edge_signature(saturated), character(0))
})

test_that("dag_saturate() keeps a single-node DAG intact", {
  withr::local_seed(1234)
  dag <- dagitty::dagitty("dag{x}")

  expect_no_message(expect_no_warning(saturated <- dag_saturate(dag)))

  expect_identical(unique(pull_dag_data(saturated)$name), "x")
  expect_identical(names(pull_dag(saturated)), "x")
  expect_identical(directed_edge_signature(saturated), character(0))
})

test_that("time-ordered layout keeps isolated nodes without falling back", {
  skip_if_slow()
  withr::local_seed(1234)
  dags <- list(
    one_isolated = dagitty::dagitty("dag{x -> y; z}"),
    all_isolated = dagitty::dagitty("dag{x z w}"),
    single_node = dagitty::dagitty("dag{x}")
  )

  for (dag in dags) {
    expect_no_message(
      expect_no_warning(
        tidy_dag <- tidy_dagitty(dag, layout = "time_ordered")
      )
    )

    dag_data <- pull_dag_data(tidy_dag)
    expect_setequal(unique(dag_data$name), names(dag))
    expect_true(all(is.finite(dag_data$x)))
    expect_true(all(is.finite(dag_data$y)))

    # the layout is deterministic, not a random fallback
    expect_identical(
      dag_data,
      pull_dag_data(tidy_dagitty(dag, layout = "time_ordered"))
    )
  }
})

test_that("isolated nodes sit in the first layer at their own coordinates", {
  withr::local_seed(1234)
  tidy_dag <- tidy_dagitty(
    dagitty::dagitty("dag{x -> y; z}"),
    layout = "time_ordered"
  )
  dag_data <- pull_dag_data(tidy_dag)

  z_coords <- node_coords(tidy_dag, "z")
  x_coords <- node_coords(tidy_dag, "x")
  y_coords <- node_coords(tidy_dag, "y")

  # an isolated node has no parents, so it belongs to the first time point
  expect_equal(z_coords$x, min(dag_data$x))
  expect_equal(z_coords$x, x_coords$x)
  expect_lt(z_coords$x, y_coords$x)

  # but it does not sit on top of another node
  expect_false(isTRUE(all.equal(z_coords, x_coords, check.attributes = FALSE)))

  # a DAG of only isolated nodes shares a layer without overlapping
  all_isolated <- tidy_dagitty(
    dagitty::dagitty("dag{x z w}"),
    layout = "time_ordered"
  )
  isolated_data <- dplyr::distinct(
    pull_dag_data(all_isolated),
    name,
    x,
    y
  )
  expect_equal(length(unique(isolated_data$x)), 1)
  expect_equal(length(unique(isolated_data$y)), nrow(isolated_data))
})

test_that("time_ordered_coords() closure keeps isolated nodes", {
  withr::local_seed(1234)
  dags <- list(
    one_isolated = dagitty::dagitty("dag{x -> y; z}"),
    all_isolated = dagitty::dagitty("dag{x z w}"),
    single_node = dagitty::dagitty("dag{x}")
  )

  for (dag in dags) {
    expect_no_message(
      expect_no_warning(
        tidy_dag <- tidy_dagitty(dag, layout = time_ordered_coords())
      )
    )

    dag_data <- pull_dag_data(tidy_dag)
    expect_setequal(unique(dag_data$name), names(dag))
    expect_true(all(is.finite(dag_data$x)))
    expect_true(all(is.finite(dag_data$y)))
  }
})

test_that("dagify() with time_ordered_coords() is unchanged for connected DAGs", {
  withr::local_seed(1234)

  expect_no_message(
    expect_no_warning(
      tidy_dag <- dagify(y ~ x, coords = time_ordered_coords()) |>
        tidy_dagitty()
    )
  )

  dag_data <- pull_dag_data(tidy_dag)
  expect_setequal(unique(dag_data$name), c("x", "y"))
  expect_true(all(is.finite(dag_data$x)))
  expect_true(all(is.finite(dag_data$y)))
  expect_identical(directed_edge_signature(tidy_dag), "x -> y")
})

test_that("data frames with to = NA rows keep isolated nodes when laid out", {
  withr::local_seed(1234)
  dfs <- list(
    one_isolated = data.frame(name = c("x", "z"), to = c("y", NA)),
    all_isolated = data.frame(name = c("x", "z", "w"), to = NA_character_),
    single_node = data.frame(name = "x", to = NA_character_)
  )

  for (df in dfs) {
    expect_no_message(
      expect_no_warning(
        tidy_dag <- as_tidy_dagitty(df, layout = "time_ordered")
      )
    )

    all_nodes <- union(df$name, df$to[!is.na(df$to)])
    dag_data <- pull_dag_data(tidy_dag)
    expect_setequal(unique(dag_data$name), all_nodes)
    expect_setequal(names(pull_dag(tidy_dag)), all_nodes)
    expect_true(all(is.finite(dag_data$x)))
    expect_true(all(is.finite(dag_data$y)))
  }
})

test_that("coordinate regeneration keeps isolated nodes", {
  withr::local_seed(1234)
  withr::local_options(ggdag.layout = "time_ordered")

  tidy_dag <- as_tidy_dagitty(
    data.frame(name = c("x", "z"), to = c("y", NA)),
    layout = "time_ordered"
  )

  # a data frame with no coordinate columns forces a fresh layout
  update_dag_data(tidy_dag) <- data.frame(
    name = c("x", "z", "w"),
    to = c("y", NA, NA)
  )
  tidy_dag <- update_dag(tidy_dag)

  dag_data <- pull_dag_data(tidy_dag)
  expect_setequal(unique(dag_data$name), c("x", "y", "z", "w"))
  expect_setequal(names(pull_dag(tidy_dag)), c("x", "y", "z", "w"))
  isolated_rows <- dplyr::filter(dag_data, name %in% c("z", "w"))
  expect_true(all(is.finite(isolated_rows$x)))
  expect_true(all(is.finite(isolated_rows$y)))
})

test_that("dag_saturate() into the time-ordered layout keeps all nodes", {
  withr::local_seed(1234)
  saturated <- dag_saturate(dagitty::dagitty("dag{x -> y; z}"))

  expect_no_message(
    expect_no_warning(
      tidy_dag <- tidy_dagitty(pull_dag(saturated), layout = "time_ordered")
    )
  )

  dag_data <- pull_dag_data(tidy_dag)
  expect_setequal(unique(dag_data$name), c("x", "y", "z"))
  expect_setequal(names(pull_dag(tidy_dag)), c("x", "y", "z"))
  expect_true(all(is.finite(dag_data$x)))
  expect_true(all(is.finite(dag_data$y)))
  expect_identical(directed_edge_signature(tidy_dag), "x -> y")
})

test_that("the time-ordered layout is unchanged for a fully connected DAG", {
  withr::local_seed(1234)
  napkin <- function() {
    dagify(
      a ~ u1 + u2 + z,
      z ~ u1,
      m ~ a,
      y ~ u2 + m + a
    ) |>
      tidy_dagitty(layout = "time_ordered")
  }

  expect_no_message(expect_no_warning(first_run <- napkin()))
  second_run <- napkin()

  expect_setequal(
    unique(pull_dag_data(first_run)$name),
    c("u1", "u2", "z", "a", "m", "y")
  )
  expect_true(all(is.finite(pull_dag_data(first_run)$x)))
  expect_true(all(is.finite(pull_dag_data(first_run)$y)))
  expect_identical(pull_dag_data(first_run), pull_dag_data(second_run))
})

# Separate components ---------------------------------------------------------

# A reproducible DAG on `n` nodes whose edges a seeded draw picks among the
# forward pairs. dagitty::randomDAG() draws from JavaScript's generator and
# ignores the R seed, so it cannot pin a case down.
seeded_dag <- function(n, p, seed) {
  withr::local_seed(seed)
  nodes <- paste0("x", seq_len(n))
  draw <- matrix(stats::runif(n * n) < p, n, n)
  keep <- which(upper.tri(draw) & draw, arr.ind = TRUE)
  edges <- if (nrow(keep) > 0) {
    paste(nodes[keep[, 1]], "->", nodes[keep[, 2]])
  }
  dagitty::dagitty(paste0(
    "dag { ",
    paste(c(nodes, edges), collapse = " "),
    " }"
  ))
}

# The widest stretch of the within-layer axis that holds no node, in the
# layout's units, where one unit is the distance between two time layers
largest_empty_band <- function(y) {
  y <- sort(unique(y))
  if (length(y) < 2) {
    return(0)
  }
  max(diff(y))
}

# The augmented ordering compute_time_ordered_layout() seeds the median
# sweeps with, built from the same engine input tidy_dagitty() builds
median_init_inputs <- function(dag) {
  edges <- get_dagitty_edges(dag) |>
    dplyr::filter(!is.na(to)) |>
    edges2df() |>
    add_isolated_nodes(names(dag))
  canonical_order_layers(canonical_ordering_inputs(edges))$augmented
}

within_layer_coords <- function(dag) {
  dag_data <- pull_dag_data(tidy_dagitty(dag, layout = "time_ordered"))
  unique(dag_data[, c("name", "x", "y")])
}

isolated_runaway_dag <- function() {
  dagitty::dagitty(
    "dag { x1 x2 -> x3 x2 -> x5 x4 -> x5 x4 -> x6 x3 -> x8 x4 -> x8 x7 -> x8 }"
  )
}

test_that("median_y_init() keeps an isolated node beside the rest", {
  node_gap <- 85
  init <- median_y_init(
    median_init_inputs(isolated_runaway_dag()),
    node_gap = node_gap
  )
  rest <- init[names(init) != "x1"]

  # x1 has no edges, so the sweeps never move it; the rest of the DAG must
  # not drift away from it either
  expect_gte(init[["x1"]], min(rest) - node_gap)
  expect_lte(init[["x1"]], max(rest) + node_gap)
})

test_that("median_y_init() does not drift with more sweeps", {
  node_gap <- 85
  augmented <- median_init_inputs(seeded_dag(15, 0.15, 4))
  extent <- function(sweeps) {
    diff(range(median_y_init(augmented, node_gap = node_gap, sweeps = sweeps)))
  }

  # Restoring the within-layer gaps by pushing nodes one way only carried
  # the connected nodes a little further from the isolated ones on every
  # sweep. The gaps are now restored about the layer's own positions, and
  # close_empty_bands() closes whatever separation remains, so more sweeps
  # cannot widen the layout
  expect_lte(extent(32L) - extent(16L), node_gap)
  expect_lte(extent(64L) - extent(32L), node_gap)
})

test_that("median_y_init() restores within-layer gaps without drifting", {
  # Both children of r want r's position. Restoring the gap between them
  # about that position leaves r where it is; pushing the later child away
  # instead pulls r after it, a little further every sweep.
  augmented <- list(
    layer_nodes = list("r", c("a", "b")),
    layer_assign = c(r = 0L, a = 1L, b = 1L),
    edges = data.frame(name = c("r", "r"), to = c("a", "b"))
  )

  one_sweep <- median_y_init(augmented, node_gap = 85, sweeps = 1L)
  many_sweeps <- median_y_init(augmented, node_gap = 85, sweeps = 8L)
  expect_equal(many_sweeps, one_sweep)
  expect_equal(many_sweeps[["b"]] - many_sweeps[["a"]], 85)
  expect_equal(
    many_sweeps[["r"]],
    (many_sweeps[["a"]] + many_sweeps[["b"]]) / 2
  )
})

test_that("a connected DAG does not drift apart along a single edge", {
  skip_if_slow()
  withr::local_seed(1234)
  # Connected, with {x29, x3, x32} held to the rest by x29 -> x30 alone
  coords <- within_layer_coords(seeded_dag(40, 0.06, 1))

  expect_lte(largest_empty_band(coords$y), 1)
  expect_lte(diff(range(coords$y)), 9)
})

test_that("an isolated node is laid out beside the rest of the DAG", {
  withr::local_seed(1234)
  coords <- within_layer_coords(isolated_runaway_dag())

  expect_lte(largest_empty_band(coords$y), 1)
})

test_that("separate components are laid out without an empty band between", {
  skip_if_slow()
  withr::local_seed(1234)
  cases <- expand.grid(n = c(8, 10, 12), seed = 1:40)

  for (i in seq_len(nrow(cases))) {
    dag <- seeded_dag(cases$n[[i]], 0.2, cases$seed[[i]])
    dag_edges <- dagitty::edges(dag)
    if (nrow(dag_edges) == 0) {
      next
    }
    graph <- igraph::graph_from_data_frame(
      as.data.frame(dag_edges)[, c("v", "w")],
      vertices = names(dag)
    )
    if (igraph::components(graph)$no < 2) {
      next
    }

    band <- largest_empty_band(within_layer_coords(dag)$y)
    expect(
      band <= 1,
      sprintf(
        "n = %d, seed = %d leaves an empty band of %.2f layer gaps.",
        cases$n[[i]],
        cases$seed[[i]],
        band
      )
    )
  }
})

test_that("close_empty_bands() closes only the bands nothing reaches across", {
  node_gap <- 85

  # a connected chain comes back exactly as it was, however far it spreads
  chain <- c(a = 0, b = 400, c = 900)
  expect_identical(
    close_empty_bands(chain, c(0, 400), c(400, 900), node_gap),
    chain
  )

  # a node no edge reaches is brought within node_gap, and the part beyond
  # it moves rigidly, keeping its own geometry
  apart <- c(a = 0, b = 500, c = 585)
  expect_equal(
    close_empty_bands(apart, 500, 585, node_gap),
    c(a = 0, b = 85, c = 170)
  )

  # every wide band is closed, and the order of the nodes is kept
  spread <- c(a = 0, b = 300, c = 1000)
  closed <- close_empty_bands(spread, numeric(0), numeric(0), node_gap)
  expect_equal(closed, c(a = 0, b = 85, c = 170))

  # a band narrower than node_gap is left alone
  near <- c(a = 0, b = 60)
  expect_identical(
    close_empty_bands(near, numeric(0), numeric(0), node_gap),
    near
  )

  # the drawn bow of an edge counts as reaching into the band it covers
  bowed <- c(a = 0, b = 0, c = 400)
  expect_equal(
    close_empty_bands(bowed, -10, 200, node_gap),
    c(a = 0, b = 0, c = 285)
  )
})

test_that("drawn_edge_extent() counts the bow of a curved edge", {
  positions <- list(x = c(a = 0, b = 360), y = c(a = 0, b = 100))
  # the node-only row takes no part
  edges <- data.frame(name = c("a", "b"), to = c("b", NA))

  straight <- drawn_edge_extent(positions, edges)
  expect_equal(straight, list(lo = 0, hi = 100))

  curved <- drawn_edge_extent(positions, edges, curvature = c(0.5, 0))
  bow <- curve_spline_depth_ratio * 0.5 * sqrt(360^2 + 100^2)
  expect_equal(curved, list(lo = -bow, hi = 100 + bow))
})

# The widest empty stretch of the within-layer axis that no directed edge
# crosses, so that only bidirected edges, or nothing, tie the two sides
largest_loose_band <- function(coords, dag) {
  y <- stats::setNames(coords$y, coords$name)
  levels <- sort(unique(y))
  if (length(levels) < 2) {
    return(0)
  }
  dag_edges <- as.data.frame(dagitty::edges(dag))
  directed <- dag_edges[dag_edges$e == "->", , drop = FALSE]
  gaps <- diff(levels)
  mids <- levels[-1] - gaps / 2
  tied <- vapply(
    mids,
    function(mid) any((y[directed$v] - mid) * (y[directed$w] - mid) < 0),
    logical(1)
  )
  max(0, gaps[!tied])
}

test_that("parts joined only by a bidirected edge are laid out side by side", {
  skip_if_slow()
  withr::local_seed(1234)
  dags <- c(
    # {v5, v10} is joined to the rest by v1 <-> v10 alone
    "dag { v1 -> v3 v1 -> v4 v1 -> v6 v1 -> v7 v1 -> v2 v3 -> v4 v3 -> v6
      v3 -> v7 v4 -> v6 v4 -> v8 v6 -> v7 v6 -> v8 v2 -> v8 v5 -> v10
      v1 <-> v10 }",
    "dag { v2 -> v10 v9 -> v10 v7 -> v11 v1 <-> v11 v5 -> v9 v5 -> v7
      v5 -> v10 v4 <-> v7 v8 -> v11 v6 -> v9 v2 -> v11 v2 -> v4 v4 -> v5
      v4 <-> v8 v6 <-> v10 v4 -> v10 v3 <-> v5 v6 -> v11 v4 -> v6 v3 -> v9 }",
    "dag { v4 -> v6 v3 -> v8 v1 -> v6 v4 -> v8 v4 -> v5 v1 -> v3 v4 -> v7
      v1 <-> v2 v3 -> v5 v1 -> v7 v5 -> v6 }"
  )

  for (txt in dags) {
    dag <- dagitty::dagitty(txt)
    band <- largest_loose_band(within_layer_coords(dag), dag)
    expect(
      band <= 1,
      sprintf("%s leaves a loose band of %.2f layer gaps.", txt, band)
    )
  }
})

test_that("a band that only a bidirected edge crosses is closed to the node gap", {
  # {v5, v10} is held to the rest by v1 <-> v10 alone. The arc is drawn, but
  # it holds no band open, so the two parts end one node gap apart
  directed <- paste(
    "v1->v3 v1->v4 v1->v6 v1->v7 v1->v2 v3->v4 v3->v6 v3->v7 v4->v6",
    "v4->v8 v6->v7 v6->v8 v2->v8 v5->v10"
  )
  edges <- canonical_dag_edges(strsplit(directed, " ", fixed = TRUE)[[1]])
  edges$direction <- ifelse(is.na(edges$to), NA, "->")
  edges <- rbind(edges, data.frame(name = "v1", to = "v10", direction = "<->"))
  coords <- compute_time_ordered_layout(edges)
  y <- stats::setNames(coords$y, coords$name)
  pair <- y[c("v5", "v10")]
  rest <- y[setdiff(names(y), c("v5", "v10"))]

  # one node gap is 85 internal units, and one layer gap 180
  gap <- max(min(pair) - max(rest), min(rest) - max(pair))
  expect_lte(gap, 85 / 180 + 1e-9)
})

# A seeded DAG of `sizes` nodes in which each pair of nodes is joined by a
# directed edge with a probability drawn for the DAG, or else by a
# bidirected one with probability `p_bidirected`
seeded_mixed_dag <- function(seed, sizes = 4:12, p_bidirected = 0.08) {
  withr::with_seed(seed, {
    n <- sample(sizes, 1)
    nodes <- paste0("v", seq_len(n))
    p <- stats::runif(1, 0.08, 0.4)
    edges <- character(0)
    for (i in seq_len(n - 1)) {
      for (j in (i + 1):n) {
        u <- stats::runif(1)
        if (u < p) {
          edges <- c(edges, paste(nodes[i], "->", nodes[j]))
        } else if (u < p + p_bidirected) {
          edges <- c(edges, paste(nodes[i], "<->", nodes[j]))
        }
      }
    }
    roles <- sample(nodes, min(n, 2))
    roles <- c(paste(roles[1], "[exposure]"), paste(roles[2], "[outcome]"))
    dagitty::dagitty(paste0(
      "dag { ",
      paste(c(nodes, roles, sample(edges)), collapse = " "),
      " }"
    ))
  })
}

# The nodes the drawn edges of a laid out DAG pass through, with each
# bidirected arc traced as the default engine draws it, counted as the layout
# scores its candidates
nodes_on_drawn_edges <- function(coords, dag) {
  dag_edges <- as.data.frame(dagitty::edges(dag))
  if (nrow(dag_edges) == 0) {
    return(0L)
  }
  count_node_edge_overlaps(
    coords,
    data.frame(name = dag_edges$v, to = dag_edges$w),
    node_radius_data(16),
    curvature = ifelse(
      dag_edges$e == "<->",
      engine_trace_curvature(0.3, "ggraph"),
      0
    )
  )
}

test_that("closing a band leaves the bidirected arcs clear of the nodes", {
  withr::local_seed(1234)
  # v11 sits beside the v6 <-> v7 arc. Closing the band under the arc
  # without checking it moved v11 onto the arc as drawn
  dag <- dagitty::dagitty(
    "dag { v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v9 [exposure] v5 [outcome]
      v3 -> v11 v6 <-> v7 v2 -> v8 v9 <-> v12 v2 <-> v7 v2 <-> v5 v5 <-> v8
      v2 -> v10 v4 -> v7 v1 <-> v3 v5 -> v7 }"
  )
  coords <- within_layer_coords(dag)

  expect_identical(nodes_on_drawn_edges(coords, dag), 0L)
})

# The DAG's within-layer coordinates, with the message the layout gives for
# an exposure and outcome it leaves on one layer muffled
quiet_within_layer_coords <- function(dag) {
  withCallingHandlers(
    within_layer_coords(dag),
    ggdag_message = function(cnd) {
      if (grepl("was not shifted", conditionMessage(cnd), fixed = TRUE)) {
        rlang::cnd_muffle(cnd)
      }
    }
  )
}

test_that("closing the bands puts no more nodes on the drawn edges", {
  skip_if_slow()
  withr::local_seed(1234)
  total <- 0L
  for (seed in 1:60) {
    dag <- seeded_mixed_dag(seed)
    if (!any(dagitty::edges(dag)$e == "<->")) {
      next
    }
    total <- total + nodes_on_drawn_edges(quiet_within_layer_coords(dag), dag)
  }

  # The layout drew 5 nodes on the edges of these 50 DAGs before it closed
  # the bands between their parts at all
  expect_lte(total, 5)
})

test_that("close_separating_bands() never crosses more nodes than it was given", {
  skip_if_slow()
  withr::local_seed(1234)
  real_close <- close_separating_bands
  closes <- new.env(parent = emptyenv())
  closes$checked <- 0L
  closes$raised <- 0L
  on_edges <- function(positions, edges_df, curvature, node_radius) {
    coords <- data.frame(
      name = names(positions$x),
      x = unname(positions$x),
      y = unname(positions$y[names(positions$x)])
    )
    count_node_edge_overlaps(coords, edges_df, node_radius, curvature)
  }
  local_mocked_bindings(
    close_separating_bands = function(positions, edges_df, curvature, ...) {
      closed <- real_close(positions, edges_df, curvature, ...)
      radius <- list(...)$node_radius
      closes$checked <- closes$checked + 1L
      if (
        on_edges(closed, edges_df, curvature, radius) >
          on_edges(positions, edges_df, curvature, radius)
      ) {
        closes$raised <- closes$raised + 1L
      }
      closed
    }
  )

  # Mostly bidirected DAGs, where most bands only bidirected arcs cross
  for (seed in 1:20) {
    quiet_within_layer_coords(
      seeded_mixed_dag(1000 + seed, sizes = 5:10, p_bidirected = 0.25)
    )
  }

  expect_gt(closes$checked, 0L)
  expect_identical(closes$raised, 0L)
})

# How the time-ordered layout of `dag` draws: the nodes on its drawn edges,
# its edge crossings, and its extent along the within-layer axis
drawn_layout_scores <- function(
  dag,
  ...,
  engine = "ggraph",
  curvature = 0.3,
  node_size = 16
) {
  withr::local_options(
    ggdag.edge_engine = engine,
    ggdag.curvature = curvature,
    ggdag.node_size = node_size
  )
  tidied <- tidy_dagitty(dag, layout = "time_ordered", ...)
  coords <- as.data.frame(unique(pull_dag_data(tidied)[, c("name", "x", "y")]))
  dag_edges <- dagitty::edges(dag)
  edges <- data.frame(
    name = as.character(dag_edges$v),
    to = as.character(dag_edges$w)
  )
  traced <- engine_trace_curvature(curvature, engine)
  c(
    on_edges = count_node_edge_overlaps(
      coords,
      edges,
      node_radius_data(node_size),
      ifelse(dag_edges$e == "<->", traced, 0)
    ),
    crossings = count_edge_crossings(coords, edges),
    extent = diff(range(coords$y))
  )
}

test_that("closing the bands keeps a close that is already clear of the nodes", {
  # Rerunning the correction after a close that put no node on an edge
  # spread these layouts out, and drew more crossings, for no fewer nodes on
  # the edges. Each is held to what the close alone drew.
  skip_if_slow()
  mixed <- dagitty::dagitty(
    "dag { v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v5 [exposure] v9 [outcome]
      v4 -> v8 v1 -> v2 v1 <-> v12 v8 -> v12 v1 -> v3 v3 -> v8 v3 <-> v12
      v5 -> v6 v8 -> v10 v5 <-> v9 v3 -> v10 v7 -> v11 v3 <-> v7 v8 <-> v9 }"
  )
  scores <- drawn_layout_scores(mixed)
  expect_lte(scores[["on_edges"]], 1)
  expect_lte(scores[["crossings"]], 8)
  expect_lte(scores[["extent"]], 2.25)

  tiered <- dagitty::dagitty(
    "dag { v1 v2 v3 v4 v5 v6 v7 v8 v9 v10 v11 v12 v11 [exposure] v6 [outcome]
      v5 -> v11 v2 -> v11 v9 <-> v10 v3 <-> v5 v2 <-> v8 v3 <-> v6
      v6 <-> v10 v4 -> v6 v5 <-> v8 v2 -> v9 v3 <-> v11 v10 <-> v11 v1 -> v6
      v5 <-> v10 v2 <-> v4 v8 -> v10 v5 <-> v7 v2 <-> v10 v3 <-> v10
      v9 <-> v12 v4 -> v9 v1 <-> v3 v3 -> v7 v7 -> v11 v1 <-> v7 v6 <-> v11
      v1 -> v2 v4 <-> v12 v11 <-> v12 v7 -> v10 v3 <-> v9 v4 <-> v10
      v9 -> v11 v2 <-> v12 v2 <-> v5 v6 -> v9 }"
  )
  expect_warning(
    scores <- drawn_layout_scores(
      tiered,
      engine = "ggarrow",
      .vars = list(
        c("v1", "v2", "v3"),
        c("v4", "v5", "v6", "v7"),
        c("v8", "v9", "v10", "v11"),
        "v12"
      ),
      optimize = TRUE
    ),
    class = "ggdag_tier_violation_warning"
  )
  expect_lte(scores[["on_edges"]], 7)
  expect_lte(scores[["crossings"]], 68)
  expect_lte(scores[["extent"]], 3.55)

  large <- dagitty::dagitty(
    "dag { v1 v2 v3 v4 v5 v6 v7 v8 v4 [exposure] v6 [outcome] v3 -> v4
      v2 <-> v5 v2 <-> v6 v5 -> v7 v5 <-> v8 v1 <-> v8 v2 <-> v7 v3 <-> v8
      v3 <-> v6 v2 <-> v3 v4 <-> v5 v7 <-> v8 v1 <-> v6 }"
  )
  scores <- drawn_layout_scores(large, node_size = 64, curvature = 0.6)
  expect_lte(scores[["on_edges"]], 1)
  expect_lte(scores[["crossings"]], 2)
  expect_lte(scores[["extent"]], 6.88)
})

test_that("closing the bands spreads a layout further only to clear nodes", {
  skip_if_slow()
  withr::local_seed(1234)
  real_close <- close_separating_bands
  closes <- new.env(parent = emptyenv())
  closes$checked <- 0L
  closes$wider <- 0L
  on_edges <- function(positions, edges_df, curvature, node_radius) {
    coords <- data.frame(
      name = names(positions$x),
      x = unname(positions$x),
      y = unname(positions$y[names(positions$x)])
    )
    count_node_edge_overlaps(coords, edges_df, node_radius, curvature)
  }
  local_mocked_bindings(
    close_separating_bands = function(
      positions,
      edges_df,
      curvature,
      bidirected,
      node_radius,
      node_gap,
      ...
    ) {
      out <- real_close(
        positions,
        edges_df,
        curvature,
        bidirected,
        node_radius,
        node_gap,
        ...
      )
      # The close of every band no directed edge crosses, which the other
      # answers are measured against
      reach <- drawn_edge_extent(
        positions,
        edges_df[!bidirected, , drop = FALSE],
        curvature[!bidirected]
      )
      plain <- positions
      plain$y <- close_empty_bands(positions$y, reach$lo, reach$hi, node_gap)
      closes$checked <- closes$checked + 1L
      if (
        diff(range(out$y)) > diff(range(plain$y)) + 1e-9 &&
          on_edges(out, edges_df, curvature, node_radius) >=
            on_edges(plain, edges_df, curvature, node_radius)
      ) {
        closes$wider <- closes$wider + 1L
      }
      out
    }
  )

  for (seed in 1:40) {
    quiet_within_layer_coords(
      seeded_mixed_dag(1000 + seed, sizes = 5:12, p_bidirected = 0.25)
    )
  }

  expect_gt(closes$checked, 0L)
  expect_identical(closes$wider, 0L)
})

test_that("closing the bands leaves large nodes a node gap apart", {
  # Nodes drawn four times the default size are spaced wider than the gap
  # between time points, so a band narrowed to a layer gap would draw the
  # two chains' nodes into one another
  positions <- list(
    x = c(a1 = 0, a2 = 180, a3 = 360, b1 = 0, b2 = 180, b3 = 360),
    y = c(a1 = 0, a2 = 11.496, a3 = 0.186, b1 = 700, b2 = 556.96, b3 = 785.993)
  )
  edges <- data.frame(
    name = c("a1", "a2", "b1", "b2", "a3", "a3", "a2"),
    to = c("a2", "a3", "b2", "b3", "b3", "b2", "b1"),
    direction = c("->", "->", "->", "->", "<->", "<->", "<->")
  )
  bidirected <- edges$direction == "<->"
  closed <- close_separating_bands(
    positions,
    edges,
    curvature = ifelse(bidirected, engine_trace_curvature(0.3, "ggraph"), 0),
    bidirected = bidirected,
    node_radius = 104,
    node_gap = 241,
    layer_gap = 180,
    recorrect = identity
  )

  band <- min(closed$y[c("b1", "b2", "b3")]) -
    max(closed$y[c("a1", "a2", "a3")])
  expect_gte(band, 241 - 1e-9)
})

test_that("closing the bands reruns the correction only where it can help and is weighed", {
  skip_if_slow()
  withr::local_seed(1234)
  real_close <- close_separating_bands
  reruns <- new.env(parent = emptyenv())
  reruns$seen <- 0L
  reruns$unweighed <- 0L
  reruns$needless <- 0L
  local_mocked_bindings(
    close_separating_bands = function(
      positions,
      edges_df,
      curvature,
      bidirected,
      node_radius,
      ...,
      recorrect
    ) {
      weighed <- correction_can_rerun(
        edges_df[!bidirected, , drop = FALSE],
        edges_df[bidirected, , drop = FALSE],
        names(positions$x)
      )
      real_close(
        positions,
        edges_df,
        curvature,
        bidirected,
        node_radius,
        ...,
        recorrect = function(positions) {
          reruns$seen <- reruns$seen + 1L
          if (!weighed) {
            reruns$unweighed <- reruns$unweighed + 1L
          }
          # A close that leaves no node on an edge has nothing to clear
          coords <- data.frame(
            name = names(positions$x),
            x = unname(positions$x),
            y = unname(positions$y[names(positions$x)])
          )
          if (
            count_node_edge_overlaps(
              coords,
              edges_df,
              node_radius,
              curvature
            ) ==
              0
          ) {
            reruns$needless <- reruns$needless + 1L
          }
          recorrect(positions)
        }
      )
    }
  )

  for (seed in 1:40) {
    quiet_within_layer_coords(
      seeded_mixed_dag(1000 + seed, sizes = 5:12, p_bidirected = 0.25)
    )
  }

  expect_gt(reruns$seen, 0L)
  expect_identical(reruns$unweighed, 0L)
  expect_identical(reruns$needless, 0L)
})

test_that("closing the bands counts each placement it weighs once", {
  # Nodes five times the default size raise the narrowed widths to the node
  # gap, so the widths coincide and narrowing can leave the held bands as
  # they were
  skip_if_slow()
  mixed_edges <- function(seed, n = 10) {
    withr::with_seed(seed, {
      nodes <- paste0("v", seq_len(n))
      pairs <- t(utils::combn(nodes, 2))
      u <- stats::runif(nrow(pairs))
      kept <- u < 0.4
      data.frame(
        name = c(pairs[kept, 1], nodes),
        to = c(pairs[kept, 2], rep(NA, n)),
        direction = c(ifelse(u[kept] < 0.15, "->", "<->"), rep(NA, n))
      )
    })
  }
  real_close <- close_separating_bands
  real_count <- count_node_edge_overlaps
  counted <- new.env(parent = emptyenv())
  counted$inside <- FALSE
  counted$placements <- list()
  counted$repeats <- 0L
  local_mocked_bindings(
    close_separating_bands = function(...) {
      counted$inside <- TRUE
      counted$placements <- list()
      on.exit(counted$inside <- FALSE)
      real_close(...)
    },
    count_node_edge_overlaps = function(coords, ...) {
      if (counted$inside) {
        for (seen in counted$placements) {
          if (identical(seen, coords)) {
            counted$repeats <- counted$repeats + 1L
            break
          }
        }
        counted$placements[[length(counted$placements) + 1L]] <- coords
      }
      real_count(coords, ...)
    }
  )

  for (seed in 1:15) {
    compute_time_ordered_layout(mixed_edges(seed), node_scale = 5)
  }

  expect_gt(length(counted$placements), 0L)
  expect_identical(counted$repeats, 0L)
})
