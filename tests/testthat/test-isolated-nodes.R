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

  # Each sweep used to restore the within-layer gaps by pushing nodes one
  # way only, so every sweep carried the connected nodes further from the
  # isolated ones and the extent grew without bound
  expect_lte(extent(32L) - extent(16L), node_gap)
  expect_lte(extent(64L) - extent(32L), node_gap)
})

test_that("an isolated node is laid out beside the rest of the DAG", {
  withr::local_seed(1234)
  coords <- within_layer_coords(isolated_runaway_dag())

  expect_lte(largest_empty_band(coords$y), 1)
})

test_that("separate components are laid out without an empty band between", {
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

test_that("median_y_init() treats a bidirected edge as joining its nodes", {
  # Restoring the gaps carries p and q upward a little every sweep, away from
  # w, which no directed edge reaches
  augmented <- list(
    layer_nodes = list(c("w", "p", "q"), "r"),
    layer_assign = c(w = 0L, p = 0L, q = 0L, r = 1L),
    edges = data.frame(name = c("p", "q"), to = c("r", "r"))
  )

  unjoined <- median_y_init(augmented, node_gap = 85)
  expect_equal(unjoined[["p"]] - unjoined[["w"]], 85)

  # drawn joined to p, w keeps the distance the sweeps left between them
  joined <- median_y_init(
    augmented,
    node_gap = 85,
    bidirected = data.frame(name = "w", to = "p")
  )
  expect_gt(joined[["p"]] - joined[["w"]], 85)
  expect_equal(joined[["q"]] - joined[["p"]], unjoined[["q"]] - unjoined[["p"]])
  expect_equal(joined[["r"]] - joined[["p"]], unjoined[["r"]] - unjoined[["p"]])
})
