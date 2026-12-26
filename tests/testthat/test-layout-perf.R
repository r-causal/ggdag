# Output invariance and performance pins for the layer-ordering engine.
#
# The invariance tests pin the current output of order_layers() and
# compute_time_ordered_layout() on the 22 canonical DAGs against
# fixtures/layout-invariance.rds, regenerated only on purpose with
# tests/testthat/fixtures/make-layout-fixtures.R. Any optimization of the
# ordering engine or the wired layout path must reproduce the layer orderings
# exactly and the coordinates to within floating-point noise (1e-10), since
# processors can disagree in the last binary digit of the same arithmetic.
# Repeated runs on one machine must still agree exactly.
#
# The size guard tests always run. A DAG whose long edges pass over too many
# nodes, or whose traced arcs pass too many, skips the force simulation and the
# greedy correction, so it is laid out in well under a second rather than in
# several; each guard test caps its own run time so that losing the guard fails
# the test instead of stalling the suite.
#
# The performance tests are opt-in: they run only when the environment
# variable GGDAG_RUN_PERF_TESTS is set to a non-empty value, for example
#   GGDAG_RUN_PERF_TESTS=1 Rscript -e 'devtools::test(filter = "layout-perf")'
# They pin interactive speed on large_epi, the largest canonical DAG:
# order_layers() under 40 ms and compute_time_ordered_layout() under 100 ms
# (median over bench::mark() iterations). They also pin the refined layout of
# seeded random DAGs of 80 and 150 nodes under 1 and 3 seconds, the
# ordering of two layers of 250 nodes each under a second, and the overlap
# count of 2,000 straight edges against 722 nodes under a quarter of a
# second.

# A seeded random DAG over x1, ..., xn, shaped like the engine's real input:
# each pair i < j is joined by x_i -> x_j with probability p, and every node
# with no outgoing edge gets a to = NA row.
random_layout_edges <- function(n, p, seed) {
  nodes <- paste0("x", seq_len(n))
  joined <- withr::with_seed(
    seed,
    upper.tri(diag(n)) & matrix(stats::runif(n * n) < p, n, n)
  )
  pairs <- which(joined, arr.ind = TRUE)
  pairs <- pairs[order(pairs[, 1], pairs[, 2]), , drop = FALSE]
  edges <- data.frame(
    name = nodes[pairs[, 1]],
    to = nodes[pairs[, 2]],
    stringsAsFactors = FALSE
  )
  sinks <- setdiff(nodes, edges$name)
  rbind(
    edges,
    data.frame(name = sinks, to = NA_character_, stringsAsFactors = FALSE)
  )
}

# Invariance -------------------------------------------------------------------

test_that("order_layers is deterministic and matches the pinned fixture", {
  skip_if_slow()
  fixture <- readRDS(test_path("fixtures", "layout-invariance.rds"))
  expect_identical(names(fixture), names(canonical_dag_specs))

  for (nm in names(canonical_dag_specs)) {
    edges <- canonical_dag_edges(canonical_dag_specs[[nm]])
    inputs <- canonical_ordering_inputs(edges)

    first <- canonical_order_layers(inputs)
    second <- canonical_order_layers(inputs)

    expect_identical(
      first,
      second,
      label = paste0(nm, ": first order_layers() run"),
      expected.label = paste0(nm, ": second order_layers() run")
    )
    expect_identical(
      first,
      fixture[[nm]]$ordering,
      label = paste0(nm, ": order_layers() output"),
      expected.label = paste0(nm, ": pinned ordering fixture")
    )
  }
})

test_that("time-ordered coordinates are deterministic and match the fixture", {
  skip_if_slow()
  fixture <- readRDS(test_path("fixtures", "layout-invariance.rds"))

  for (nm in names(canonical_dag_specs)) {
    edges <- canonical_dag_edges(canonical_dag_specs[[nm]])

    first <- compute_time_ordered_layout(edges)
    second <- compute_time_ordered_layout(edges)

    expect_identical(
      first,
      second,
      label = paste0(nm, ": first layout run"),
      expected.label = paste0(nm, ": second layout run")
    )
    expect_equal(
      first,
      fixture[[nm]]$coords,
      tolerance = 1e-10,
      label = paste0(nm, ": layout coordinates"),
      expected.label = paste0(nm, ": pinned coordinate fixture")
    )
  }
})

test_that("geometry variants are deterministic and match the fixture", {
  fixture <- readRDS(test_path("fixtures", "layout-invariance.rds"))

  napkin_edges <- canonical_dag_edges(canonical_dag_specs$napkin)
  no_force_first <- compute_time_ordered_layout(napkin_edges, force_y = FALSE)
  no_force_second <- compute_time_ordered_layout(napkin_edges, force_y = FALSE)
  expect_identical(
    no_force_first,
    no_force_second,
    label = "napkin: first force_y = FALSE run",
    expected.label = "napkin: second force_y = FALSE run"
  )
  expect_equal(
    no_force_first,
    fixture$napkin$coords_no_force,
    tolerance = 1e-10,
    label = "napkin: force_y = FALSE coordinates",
    expected.label = "napkin: pinned force_y = FALSE fixture"
  )

  epi_edges <- canonical_dag_edges(canonical_dag_specs$large_epi)
  scaled_first <- compute_time_ordered_layout(epi_edges, node_scale = 1.25)
  scaled_second <- compute_time_ordered_layout(epi_edges, node_scale = 1.25)
  expect_identical(
    scaled_first,
    scaled_second,
    label = "large_epi: first node_scale = 1.25 run",
    expected.label = "large_epi: second node_scale = 1.25 run"
  )
  expect_equal(
    scaled_first,
    fixture$large_epi$coords_scaled,
    tolerance = 1e-10,
    label = "large_epi: node_scale = 1.25 coordinates",
    expected.label = "large_epi: pinned node_scale = 1.25 fixture"
  )
})

test_that("arc_points() traces every arc as sample_curved_edge() does", {
  # The correction pass traces all of its arcs at once, so each point has to
  # be the one the scalar helper traces, bit for bit, zero-length arcs too
  skip_if_slow()
  x <- withr::with_seed(3, stats::runif(40, -500, 500))
  y <- withr::with_seed(4, stats::runif(40, -500, 500))
  xend <- c(withr::with_seed(5, stats::runif(38, -500, 500)), x[39:40])
  yend <- c(withr::with_seed(6, stats::runif(38, -500, 500)), y[39:40])

  for (curvature in c(-0.6, 0.3)) {
    traced <- arc_points(x, y, xend, yend, curvature)
    for (i in seq_along(x)) {
      single <- sample_curved_edge(x[i], y[i], xend[i], yend[i], curvature)
      expect_identical(traced$x[i, ], single$x)
      expect_identical(traced$y[i, ], single$y)
    }
  }
})

# The (arc, node) pairs closer than `clearance`, found one arc and one node
# at a time with the scalar tracer: every node but the arc's endpoints, or,
# with `layer_assign`, every node on a layer strictly between them.
scalar_arc_hits <- function(
  positions,
  arcs,
  clearance,
  curvature,
  layer_assign = NULL
) {
  nodes <- names(positions$x)
  hits <- list()
  for (a in seq_len(nrow(arcs))) {
    u <- arcs$name[[a]]
    v <- arcs$to[[a]]
    traced <- sample_curved_edge(
      positions$x[[u]],
      positions$y[[u]],
      positions$x[[v]],
      positions$y[[v]],
      curvature
    )
    for (w in setdiff(nodes, c(u, v))) {
      if (!is.null(layer_assign)) {
        ends <- layer_assign[c(u, v)]
        if (layer_assign[[w]] <= min(ends) || layer_assign[[w]] >= max(ends)) {
          next
        }
      }
      dist <- min(sqrt(
        (positions$x[[w]] - traced$x)^2 + (positions$y[[w]] - traced$y)^2
      ))
      if (dist < clearance) {
        hits[[length(hits) + 1L]] <- data.frame(
          edge_from = u,
          edge_to = v,
          node = w,
          dist = dist,
          stringsAsFactors = FALSE
        )
      }
    }
  }
  if (length(hits) == 0L) {
    return(data.frame(
      edge_from = character(0),
      edge_to = character(0),
      node = character(0),
      dist = numeric(0),
      stringsAsFactors = FALSE
    ))
  }
  out <- do.call(rbind, hits)
  rownames(out) <- NULL
  out
}

# Six nodes on each of five layers, close enough together that the traced
# arcs pass near many of them, on the internal scale of the layout.
arc_scene <- function(seed) {
  layer_assign <- stats::setNames(rep(0:4, each = 6), paste0("n", 1:30))
  y <- withr::with_seed(seed, stats::runif(30, -160, 160))
  list(
    positions = list(
      x = stats::setNames(layer_assign * 180, names(layer_assign)),
      y = stats::setNames(y, names(layer_assign))
    ),
    layer_assign = layer_assign
  )
}

test_that("find_arc_overlaps() finds what the scalar tracer finds", {
  skip_if_slow()
  for (seed in 1:4) {
    scene <- arc_scene(seed)
    nodes <- names(scene$positions$x)
    ends <- withr::with_seed(seed + 10, replicate(12, sample(nodes, 2)))
    # same-layer pairs too, whose arcs bow into the neighbouring layers
    bidirected <- data.frame(
      name = c(ends[1, ], "n1", "n13"),
      to = c(ends[2, ], "n2", "n15"),
      stringsAsFactors = FALSE
    )
    for (curvature in c(-0.34, 0.3, 0.8)) {
      found <- find_arc_overlaps(scene$positions, bidirected, 26, curvature)
      expected <- scalar_arc_hits(scene$positions, bidirected, 34, curvature)
      expect_gt(nrow(expected), 0L)
      expect_identical(found, expected)
    }
  }

  # A bidirected arc is checked against every node, not only those on the
  # layers between its ends
  scene <- arc_scene(1)
  bidirected <- data.frame(name = "n1", to = "n2")
  found <- find_arc_overlaps(scene$positions, bidirected, 26, 0.8)
  expect_identical(
    found,
    scalar_arc_hits(scene$positions, bidirected, 34, 0.8)
  )
})

test_that("find_spanning_arc_overlaps() finds what the scalar tracer finds", {
  skip_if_slow()
  for (seed in 1:4) {
    scene <- arc_scene(seed)
    nodes <- names(scene$positions$x)
    la <- scene$layer_assign
    pairs <- withr::with_seed(seed + 20, replicate(40, sample(nodes, 2)))
    spans <- abs(la[pairs[2, ]] - la[pairs[1, ]]) >= 2
    from <- ifelse(la[pairs[1, ]] < la[pairs[2, ]], pairs[1, ], pairs[2, ])
    to <- ifelse(la[pairs[1, ]] < la[pairs[2, ]], pairs[2, ], pairs[1, ])
    spanning <- unique(data.frame(
      name = from[spans],
      to = to[spans],
      stringsAsFactors = FALSE
    ))
    for (curvature in c(-0.34, 0.3, 0.8)) {
      found <- find_spanning_arc_overlaps(
        scene$positions,
        spanning,
        la,
        26,
        curvature
      )
      expected <- scalar_arc_hits(scene$positions, spanning, 34, curvature, la)
      expect_gt(nrow(expected), 0L)
      expect_identical(found, expected)
      # nodes outside the layers an arc spans would have been hits as well,
      # so the restriction to those layers is what the comparison checks
      expect_gt(
        nrow(scalar_arc_hits(scene$positions, spanning, 34, curvature)),
        nrow(expected)
      )
    }
  }
})

test_that("find_arc_overlaps() finds a node just inside the clearance past the bow's apex", {
  # The arc between two nodes of one layer bows furthest from the chord at
  # its middle, so a node just inside the clearance beyond that point is
  # nearer to it than to any other traced point
  positions <- list(
    x = c(a = 0, b = 0, w = 0),
    y = c(a = -300, b = 300, w = 0)
  )
  arc <- sample_curved_edge(0, -300, 0, 300, 0.8)
  apex <- which.max(abs(arc$x))
  positions$x[["w"]] <- arc$x[[apex]] + sign(arc$x[[apex]]) * 33
  positions$y[["w"]] <- arc$y[[apex]]
  bidirected <- data.frame(name = "a", to = "b")

  expected <- scalar_arc_hits(positions, bidirected, 34, 0.8)
  expect_identical(nrow(expected), 1L)
  expect_identical(
    find_arc_overlaps(positions, bidirected, 26, 0.8),
    expected
  )
})

test_that("arc_trace() traces an arc as sample_curved_edge() does", {
  ends <- list(
    c(0, 0, 360, 0),
    c(0, -300, 0, 300),
    c(180, 40, 0, -220),
    c(10, 10, 10, 10)
  )
  for (e in ends) {
    for (curvature in c(-0.8, -0.34, 0, 0.3, 0.8)) {
      expected <- sample_curved_edge(e[[1]], e[[2]], e[[3]], e[[4]], curvature)
      traced <- arc_trace(e[[1]], e[[2]], e[[3]], e[[4]], curvature)
      expect_identical(traced$x, expected$x)
      expect_identical(traced$y, expected$y)
    }
  }
})

test_that("the greedy correction leaves a node beyond the end of an edge", {
  # w projects onto the line through u -> v before u, where the straight
  # edge does not run, so it is not on the edge however near the line it is
  positions <- list(
    x = c(u = 0, w = 180, v = 360),
    y = c(u = 0, w = -100, v = 2000)
  )
  layer_assign <- c(u = 0L, w = 1L, v = 2L)
  edges <- data.frame(name = "u", to = "v", direction = "->")
  reported <- new.env()
  reported$calls <- 0L
  # The straight check reports the pair once, as it would have before an
  # earlier fix moved u or v
  local_mocked_bindings(
    find_overlaps = function(...) {
      reported$calls <- reported$calls + 1L
      data.frame(
        edge_from = "u",
        edge_to = "v",
        node = "w",
        dist = 0,
        stringsAsFactors = FALSE
      )[seq_len(reported$calls == 1L), ]
    }
  )
  corrected <- greedy_post_correction(
    positions,
    edges,
    layer_assign,
    trace_curvature = 0.3
  )
  expect_identical(corrected$y, positions$y)
})

test_that("the greedy correction moves a node off the bow of a spanning arc", {
  # w sits on the arc u -> v bows into, which the straight chord clears
  curvature <- 0.8
  bow <- arc_trace(0, 0, 360, 0, curvature)
  apex <- which.max(abs(bow$y))
  expect_gt(abs(bow$y[[apex]]), 40)
  positions <- list(
    x = c(u = 0, w = 180, v = 360),
    y = c(u = 0, w = bow$y[[apex]], v = 0)
  )
  layer_assign <- c(u = 0L, w = 1L, v = 2L)
  edges <- data.frame(name = "u", to = "v", direction = "->")
  expect_gt(
    nrow(find_spanning_arc_overlaps(
      positions,
      edges,
      layer_assign,
      26,
      curvature
    )),
    0L
  )

  corrected <- greedy_post_correction(
    positions,
    edges,
    layer_assign,
    trace_curvature = curvature,
    spanning_arcs = TRUE
  )
  expect_identical(
    nrow(find_spanning_arc_overlaps(
      corrected,
      edges,
      layer_assign,
      26,
      curvature
    )),
    0L
  )
})

test_that("the greedy correction traces each kind of arc against its own nodes", {
  # Bidirected arcs are checked against every other node, and the arcs of
  # spanning edges only against the nodes on the layers they span
  scene <- arc_scene(2)
  edges <- data.frame(
    name = c("n1", "n2", "n7", "n1", "n3"),
    to = c("n25", "n14", "n20", "n2", "n27"),
    direction = c("->", "->", "->", "<->", "<->")
  )
  parts <- split_edge_types(edges)
  nodes <- names(scene$positions$x)
  seen <- new.env()
  find_arcs <- find_arc_overlaps
  find_spans <- find_spanning_arc_overlaps
  local_mocked_bindings(
    find_arc_overlaps = function(..., candidates) {
      seen$bidirected <- candidates
      find_arcs(..., candidates = candidates)
    },
    find_spanning_arc_overlaps = function(..., candidates) {
      seen$spanning <- candidates
      find_spans(..., candidates = candidates)
    }
  )
  greedy_post_correction(
    scene$positions,
    edges,
    scene$layer_assign,
    check_bidirected = TRUE,
    trace_curvature = 0.3,
    spanning_arcs = TRUE
  )
  expect_identical(
    seen$bidirected,
    arc_candidates(parts$bidirected, nodes)
  )
  expect_identical(
    seen$spanning,
    arc_candidates(parts$directed, nodes, scene$layer_assign)
  )
})

test_that("crossing counts past the integer range are kept exactly", {
  # Two complete layers of 330 cross choose(330, 2)^2 times, more than an
  # integer holds
  left <- paste0("a", 1:330)
  right <- paste0("b", 1:330)
  edges <- expand.grid(name = left, to = right, stringsAsFactors = FALSE)
  expect_identical(
    count_crossings_bilayer(left, right, edges),
    choose(330, 2)^2
  )
  expect_identical(
    count_crossings(
      list(left, right),
      edges,
      stats::setNames(rep(0:1, each = 330), c(left, right))
    ),
    choose(330, 2)^2
  )
})

test_that("ordering contributions past the integer range are kept exactly", {
  # a1 is joined to b2 and a2 to b1 by 50,000 edges each, so drawing a1
  # before a2 crosses 2.5 billion pairs of edges, more than an integer
  # holds. The ordering counts that from the table of the edges by their two
  # endpoints, and reorders one layer so that no edges cross
  skip_if_slow()
  edges <- data.frame(
    name = rep(c("a1", "a2"), each = 50000),
    to = rep(c("b2", "b1"), each = 50000),
    stringsAsFactors = FALSE
  )
  layer_assign <- c(a1 = 0L, a2 = 0L, b1 = 1L, b2 = 1L)
  expect_identical(
    count_crossings_bilayer(c("a1", "a2"), c("b1", "b2"), edges),
    2.5e9
  )
  expect_no_warning(
    ordered <- order_layers(
      list(c("a1", "a2"), c("b1", "b2")),
      edges,
      layer_assign
    )
  )
  expect_equal(
    count_crossings_bilayer(
      ordered$layer_nodes[[1]],
      ordered$layer_nodes[[2]],
      edges
    ),
    0
  )
})

test_that("ordering a layer whose crossings near the integer limit counts them exactly", {
  # Two layers of 305 joined completely but for 20 edges cross 2,147,482,467
  # times in the order given, 1,180 short of the largest integer, with every
  # barycenter already in order. The refinement starts from that count, and
  # trying a swap of a1 and a2 adds 4,060 to it
  skip_if_slow()
  left <- paste0("a", 1:305)
  right <- paste0("b", 1:305)
  edges <- expand.grid(name = left, to = right, stringsAsFactors = FALSE)
  gone <- rbind(
    cbind(left[1], right[291:305]),
    cbind(left[2:5], right[305]),
    cbind(left[153], right[153])
  )
  edges <- edges[
    !paste(edges$name, edges$to) %in% paste(gone[, 1], gone[, 2]),
  ]
  layer_assign <- stats::setNames(rep(0:1, each = 305), c(left, right))
  expect_identical(
    count_crossings_bilayer(left, right, edges),
    2147482467L
  )

  expect_no_warning(
    ordered <- order_layers(list(left, right), edges, layer_assign)
  )
  expect_setequal(ordered$layer_nodes[[1]], left)
  expect_setequal(ordered$layer_nodes[[2]], right)
  expect_lte(
    count_crossings_bilayer(
      ordered$layer_nodes[[1]],
      ordered$layer_nodes[[2]],
      edges
    ),
    2147482467L
  )
})

# Size guard -------------------------------------------------------------------

# Every pair i < j of `tiers` sets of `size` nodes is joined from the earlier
# set to the later one, as `as_tidy_dagitty()` saturates a list of time points.
saturated_layout_edges <- function(size, tiers) {
  sets <- lapply(seq_len(tiers), function(i) paste0("t", i, "_", seq_len(size)))
  edges <- do.call(
    rbind,
    lapply(seq_len(tiers - 1L), function(i) {
      expand.grid(
        name = sets[[i]],
        to = unlist(sets[(i + 1L):tiers]),
        stringsAsFactors = FALSE
      )
    })
  )
  rbind(
    edges,
    data.frame(
      name = sets[[tiers]],
      to = NA_character_,
      stringsAsFactors = FALSE
    )
  )
}

# The work the size guard weighs for `edges`, laid out as the engine lays it.
guard_work <- function(edges, spanning_arcs = FALSE) {
  parts <- split_edge_types(edges)
  layout_work(
    parts$directed,
    parts$bidirected,
    longest_path_layers(edges),
    spanning_arcs
  )
}

# Two time points of `k` nodes each, joined by `e` directed edges picked at
# random from the `k^2` pairs, every node with no outgoing edge given a
# to = NA row.
two_time_point_edges <- function(k, e, seed) {
  pairs <- expand.grid(
    name = paste0("a", seq_len(k)),
    to = paste0("b", seq_len(k)),
    stringsAsFactors = FALSE
  )
  edges <- pairs[sort(withr::with_seed(seed, sample(nrow(pairs), e))), ]
  sinks <- setdiff(
    c(paste0("a", seq_len(k)), paste0("b", seq_len(k))),
    edges$name
  )
  rbind(edges, data.frame(name = sinks, to = NA_character_))
}

# `tiers` time points of `k` nodes each, node j of each pointing to node j of
# the next, and `e` directed edges picked at random from the `k^2` pairs
# joining each time point to the one after the next.
skip_layout_edges <- function(tiers, k, e, seed) {
  sets <- lapply(seq_len(tiers), function(i) paste0("s", i, "_", seq_len(k)))
  matched <- do.call(
    rbind,
    lapply(seq_len(tiers - 1L), function(i) {
      data.frame(name = sets[[i]], to = sets[[i + 1L]])
    })
  )
  skips <- withr::with_seed(seed, {
    do.call(
      rbind,
      lapply(seq_len(tiers - 2L), function(i) {
        pairs <- expand.grid(
          name = sets[[i]],
          to = sets[[i + 2L]],
          stringsAsFactors = FALSE
        )
        pairs[sort(sample(nrow(pairs), e)), ]
      })
    )
  })
  rbind(
    matched,
    skips,
    data.frame(name = sets[[tiers]], to = NA_character_)
  )
}

# The weight the size guard gives the layer ordering of `directed`, worked
# out here from its definition: for each two adjacent time points, of `s1`
# and `s2` nodes, joined by `n` directed edges, the smaller of `n^2` and
# `s1 * s2 * (s1 + s2) / 8`, at 1/130 of a straight pair.
ordering_weight <- function(directed, layer_assign) {
  directed <- directed[!is.na(directed$to), , drop = FALSE]
  from <- layer_assign[directed$name]
  to <- layer_assign[directed$to]
  sizes <- table(factor(layer_assign, levels = 0:max(layer_assign)))
  total <- 0
  for (b in seq_len(max(layer_assign))) {
    n <- sum(pmin(from, to) == b - 1 & abs(to - from) == 1)
    s1 <- as.numeric(sizes[[b]])
    s2 <- as.numeric(sizes[[b + 1]])
    total <- total + min(as.numeric(n)^2, s1 * s2 * (s1 + s2) / 8)
  }
  total / 130
}

# The weight the size guard gives the comparison of the two candidate
# layouts, which measures every (drawn directed edge, node) pair for overlaps,
# at 1/200 of a straight pair.
comparison_weight <- function(directed, layer_assign) {
  sum(!is.na(directed$to)) * length(layer_assign) / 200
}

# Lay `edges` out within `seconds` of CPU time, expecting the size guard's
# message. The limit is on CPU time rather than elapsed time, so a loaded
# machine does not stop a layout the guard has made fast.
expect_guarded_layout <- function(edges, ..., seconds = 30) {
  setTimeLimit(cpu = seconds, transient = TRUE)
  on.exit(setTimeLimit(cpu = Inf), add = TRUE)
  expect_message(
    guarded <- compute_time_ordered_layout(edges, ...),
    "too large",
    class = "ggdag_layout_size_guard"
  )
  setTimeLimit(cpu = Inf)
  guarded
}

test_that("a DAG too large to refine is spaced evenly, quickly, with a message", {
  # 300 nodes and about 1,300 edges: refining this layout takes several
  # seconds even after the geometry stages were vectorized
  skip_if_slow()
  edges <- random_layout_edges(300, 0.03, seed = 1)
  expect_gt(guard_work(edges), max_layout_work)

  guarded <- expect_guarded_layout(edges)
  expect_identical(
    guarded,
    compute_time_ordered_layout(edges, force_y = FALSE)
  )
})

test_that("the size guard message says how to silence it", {
  skip_if_slow()
  edges <- random_layout_edges(300, 0.03, seed = 1)
  expect_message(
    compute_time_ordered_layout(edges),
    "force_y = FALSE",
    class = "ggdag_layout_size_guard"
  )
  expect_no_message(
    compute_time_ordered_layout(edges, force_y = FALSE),
    class = "ggdag_layout_size_guard"
  )
})

test_that("the size guard message names the option for calls without layout arguments", {
  skip_if_slow()
  edges <- random_layout_edges(300, 0.03, seed = 1)
  expect_message(
    compute_time_ordered_layout(edges),
    "call `ggdag_options_set(layout = time_ordered_coords(force_y = FALSE))`",
    fixed = TRUE,
    class = "ggdag_layout_size_guard"
  )

  # update_dag_data<- takes no layout arguments and follows the option
  tidied <- as_tidy_dagitty(edges, force_y = FALSE)
  uncoordinated <- dplyr::select(
    pull_dag_data(tidied),
    "name",
    "to",
    "direction"
  )
  expect_message(
    update_dag_data(tidied) <- uncoordinated,
    "too large",
    class = "ggdag_layout_size_guard"
  )
  old <- ggdag_options_set(layout = time_ordered_coords(force_y = FALSE))
  withr::defer(do.call(ggdag_options_set, old))
  expect_no_message(
    update_dag_data(tidied) <- uncoordinated,
    class = "ggdag_layout_size_guard"
  )
})

test_that("arcs traced along spanning edges count towards the size guard", {
  # A saturated DAG of 11 time points of 5 nodes is refined in about a second
  # and a half with straight edges, and takes about three when its spanning
  # edges are also traced as the arcs the arc and diagonal edge types draw
  edges <- saturated_layout_edges(5, 11)
  expect_lt(guard_work(edges), max_layout_work)
  expect_gt(guard_work(edges, spanning_arcs = TRUE), max_layout_work)

  for (edge_type in c("arc", "diagonal")) {
    guarded <- expect_guarded_layout(edges, edge_type = edge_type)
    expect_identical(
      guarded,
      compute_time_ordered_layout(
        edges,
        edge_type = edge_type,
        force_y = FALSE
      )
    )
  }
})

test_that("bidirected arcs count towards the size guard", {
  # 300 nodes with about 220 directed edges are refined in a fraction of a
  # second; with 300 bidirected edges more, each traced as an arc against
  # every node, the refinement takes about four
  skip_if_slow()
  edges <- random_layout_edges(300, 0.005, seed = 1)
  edges$direction <- ifelse(is.na(edges$to), NA_character_, "->")
  ends <- withr::with_seed(5, replicate(300, sample(paste0("x", 1:300), 2)))
  with_bidirected <- rbind(
    edges,
    data.frame(name = ends[1, ], to = ends[2, ], direction = "<->")
  )
  expect_lt(guard_work(edges), max_layout_work)
  expect_gt(guard_work(with_bidirected), max_layout_work)

  guarded <- expect_guarded_layout(with_bidirected)
  expect_identical(
    guarded,
    compute_time_ordered_layout(with_bidirected, force_y = FALSE)
  )
})

test_that("the size guard leaves the canonical DAGs refined", {
  skip_if_slow()
  for (nm in names(canonical_dag_specs)) {
    edges <- canonical_dag_edges(canonical_dag_specs[[nm]])
    expect_lt(guard_work(edges, spanning_arcs = TRUE), max_layout_work)
    expect_no_message(
      compute_time_ordered_layout(edges),
      class = "ggdag_layout_size_guard"
    )
  }
})

test_that("the size guard counts the pairs the geometry stages visit", {
  edges <- random_layout_edges(40, 0.15, seed = 2)
  layer_assign <- longest_path_layers(edges)
  directed <- split_edge_types(edges)$directed
  candidates <- overlap_candidates(directed, layer_assign, names(layer_assign))

  expect_gt(length(candidates$w), 0L)
  expect_equal(
    count_span_pairs(directed, layer_assign),
    length(candidates$w)
  )
})

test_that("the size guard weighs every pair the geometry stages trace", {
  edges <- random_layout_edges(40, 0.15, seed = 2)
  edges$direction <- ifelse(is.na(edges$to), NA_character_, "->")
  edges <- rbind(
    edges,
    data.frame(name = c("x3", "x9"), to = c("x30", "x12"), direction = "<->")
  )
  layer_assign <- longest_path_layers(edges)
  all_nodes <- names(layer_assign)
  parts <- split_edge_types(edges)
  directed <- parts$directed
  bidirected <- parts$bidirected
  candidates <- overlap_candidates(directed, layer_assign, all_nodes)
  straight <- length(candidates$w)
  crossed <- length(unique(candidates$w))
  spanning <- directed[
    abs(layer_assign[directed$to] - layer_assign[directed$name]) >= 2,
  ]
  traced_spans <- length(arc_candidates(spanning, all_nodes, layer_assign)$w)
  traced_bidirected <- length(arc_candidates(bidirected, all_nodes)$w)

  expect_gt(traced_spans, 0L)
  expect_identical(traced_bidirected, 2L * (length(all_nodes) - 2L))
  expect_false(correction_can_rerun(directed, bidirected, all_nodes))
  ordering <- ordering_weight(directed, layer_assign)
  comparison <- comparison_weight(directed, layer_assign)
  expect_gt(ordering, 0)
  expect_equal(
    layout_work(directed, bidirected, layer_assign, spanning_arcs = FALSE),
    straight +
      3 * nrow(spanning) +
      15 * crossed +
      0.65 * traced_bidirected +
      nrow(directed)^2 / 300 +
      ordering +
      comparison +
      30 * length(all_nodes)
  )
  expect_equal(
    layout_work(directed, bidirected, layer_assign, spanning_arcs = TRUE),
    straight +
      3 * nrow(spanning) +
      15 * crossed +
      traced_spans +
      0.65 * traced_bidirected +
      nrow(directed)^2 / 300 +
      ordering +
      comparison +
      30 * length(all_nodes)
  )
})

test_that("the size guard weighs the rerun of the correction where one can happen", {
  # 50 nodes in several parts, joined by 35 directed and 1,057 bidirected
  # edges: closing the bands between the parts reruns the correction, which
  # took the layout over twice as long as a saturated DAG of 11 time points
  # of 5 while it weighed under the limit
  skip_if_slow()
  edges <- random_layout_edges(50, 0.03, seed = 4060)
  edges$direction <- ifelse(is.na(edges$to), NA_character_, "->")
  ends <- withr::with_seed(4061, replicate(1057, sample(paste0("x", 1:50), 2)))
  with_bidirected <- rbind(
    edges,
    data.frame(name = ends[1, ], to = ends[2, ], direction = "<->")
  )
  expect_gt(guard_work(with_bidirected), max_layout_work)
  guarded <- expect_guarded_layout(with_bidirected)
  expect_identical(
    guarded,
    compute_time_ordered_layout(with_bidirected, force_y = FALSE)
  )

  parts <- split_edge_types(with_bidirected)
  layer_assign <- longest_path_layers(with_bidirected)
  expect_true(
    correction_can_rerun(parts$directed, parts$bidirected, names(layer_assign))
  )
  pairs <- count_span_pairs(parts$directed, layer_assign)
  traced_bidirected <- nrow(parts$bidirected) * (length(layer_assign) - 2)
  long_edges <- sum(
    abs(
      layer_assign[parts$directed$to] - layer_assign[parts$directed$name]
    ) >=
      2
  )
  crossed <- length(unique(
    overlap_candidates(parts$directed, layer_assign, names(layer_assign))$w
  ))
  unrerun <- 3 *
    long_edges +
    15 * crossed +
    nrow(parts$directed)^2 /
      300 +
    ordering_weight(parts$directed, layer_assign) +
    comparison_weight(parts$directed, layer_assign) +
    30 * length(layer_assign)
  # Closing the bands scores each (drawn edge, node) pair for up to 14
  # placements
  drawn_directed <- sum(!is.na(parts$directed$to))
  scored <- function(arc_weight) {
    14 *
      length(layer_assign) *
      (0.01 * nrow(parts$bidirected) + arc_weight * drawn_directed)
  }
  expect_equal(
    layout_work(
      parts$directed,
      parts$bidirected,
      layer_assign,
      spanning_arcs = FALSE
    ),
    pairs +
      0.65 * traced_bidirected +
      unrerun +
      0.65 * traced_bidirected +
      0.4 * pairs +
      scored(0.003)
  )
  expect_equal(
    layout_work(
      parts$directed,
      parts$bidirected,
      layer_assign,
      spanning_arcs = TRUE
    ),
    2 *
      pairs +
      0.65 * traced_bidirected +
      unrerun +
      0.65 * traced_bidirected +
      0.4 * 2 * pairs +
      scored(0.01)
  )

  # Directed edges that join every node leave no band for an arc alone to
  # hold open, so a few bidirected edges more weigh only their own arcs
  saturated <- saturated_layout_edges(5, 11)
  saturated$direction <- ifelse(is.na(saturated$to), NA_character_, "->")
  saturated <- rbind(
    saturated,
    data.frame(
      name = c("t1_1", "t3_2", "t6_4"),
      to = c("t2_5", "t9_1", "t11_3"),
      direction = "<->"
    )
  )
  parts <- split_edge_types(saturated)
  layer_assign <- longest_path_layers(saturated)
  expect_false(
    correction_can_rerun(parts$directed, parts$bidirected, names(layer_assign))
  )
  expect_lt(guard_work(saturated), max_layout_work)
})

test_that("the size guard weighs the placements closing the bands scores", {
  # 38 nodes: three directed edges, 32 nodes with none, and a bidirected edge
  # between every other pair. Closing the bands between the parts tries
  # every candidate it has, and scores each placement over every pair of
  # the 703 drawn edges and the 38 nodes
  nodes <- c(paste0("a", 1:3), paste0("b", 1:3), paste0("z", 1:32))
  pairs <- t(utils::combn(nodes, 2))
  pairs <- pairs[
    !paste(pairs[, 1], pairs[, 2]) %in% paste0("a", 1:3, " b", 1:3),
  ]
  edges <- data.frame(
    name = c(paste0("a", 1:3), pairs[, 1], nodes),
    to = c(paste0("b", 1:3), pairs[, 2], rep(NA, length(nodes))),
    direction = c(
      rep("->", 3),
      rep("<->", nrow(pairs)),
      rep(NA, length(nodes))
    )
  )
  expect_gt(guard_work(edges), max_layout_work)
  guarded <- expect_guarded_layout(edges)
  expect_identical(
    guarded,
    compute_time_ordered_layout(edges, force_y = FALSE)
  )
})

test_that("the size guard weighs every node", {
  # A chain has no edge that passes over a node, but the force simulation
  # pulls each node towards its neighbors one at a time on every iteration:
  # 900 nodes are refined in about as long as a saturated DAG of 11 time
  # points of 5, and 1,500 take about two and a half times as long
  skip_if_slow()
  chain <- function(n) {
    nodes <- paste0("c", seq_len(n))
    data.frame(name = nodes, to = c(nodes[-1], NA_character_))
  }
  expect_lt(guard_work(chain(900)), max_layout_work)
  expect_gt(guard_work(chain(1500)), max_layout_work)

  guarded <- expect_guarded_layout(chain(1500))
  expect_identical(
    guarded,
    compute_time_ordered_layout(chain(1500), force_y = FALSE)
  )
})

test_that("the size guard weighs the long edges of many small time points", {
  # 60 time points of 6 nodes, joined node to node and by 26 edges from each
  # time point to the one after the next. The greedy correction moves the
  # nodes in the long edges' way on every pass, and the layout took about 1.7
  # times as long as a saturated DAG of 11 time points of 5 while it weighed
  # under the limit
  skip_if_slow()
  edges <- skip_layout_edges(60, 6, 26, seed = 260)
  parts <- split_edge_types(edges)
  layer_assign <- longest_path_layers(edges)
  spans <- abs(
    layer_assign[parts$directed$to] - layer_assign[parts$directed$name]
  )
  expect_identical(sum(spans >= 2), 58L * 26L)
  # Every node but those of the first and last time points is passed over
  crossed <- overlap_candidates(
    parts$directed,
    layer_assign,
    names(layer_assign)
  )$w
  expect_length(unique(crossed), 58L * 6L)
  expect_equal(
    guard_work(edges),
    count_span_pairs(parts$directed, layer_assign) +
      3 * 58 * 26 +
      15 * 58 * 6 +
      nrow(parts$directed)^2 / 300 +
      ordering_weight(parts$directed, layer_assign) +
      comparison_weight(parts$directed, layer_assign) +
      30 * length(layer_assign)
  )
  expect_gt(guard_work(edges), max_layout_work)

  guarded <- expect_guarded_layout(edges)
  expect_identical(
    guarded,
    compute_time_ordered_layout(edges, force_y = FALSE)
  )

  # Time points of two nodes joined by four long edges each are still refined
  expect_lt(
    guard_work(skip_layout_edges(120, 2, 4, seed = 320)),
    max_layout_work
  )
})

test_that("a few hundred bidirected arcs over 200 nodes count towards the guard", {
  # 200 nodes with about 200 directed edges are refined in a fraction of a
  # second; with 255 bidirected edges more, the arcs and the extra correction
  # that pulls apart time points joined only by bidirected edges take about
  # twice as long as a saturated DAG of 11 time points of 5
  edges <- random_layout_edges(200, 0.01, seed = 7)
  edges$direction <- ifelse(is.na(edges$to), NA_character_, "->")
  ends <- withr::with_seed(8, replicate(255, sample(paste0("x", 1:200), 2)))
  with_bidirected <- rbind(
    edges,
    data.frame(name = ends[1, ], to = ends[2, ], direction = "<->")
  )
  expect_lt(guard_work(edges), max_layout_work)
  expect_gt(guard_work(with_bidirected), max_layout_work)

  guarded <- expect_guarded_layout(with_bidirected)
  expect_identical(
    guarded,
    compute_time_ordered_layout(with_bidirected, force_y = FALSE)
  )
})

test_that("two time points joined by many straight edges count towards the size guard", {
  # 361 nodes in each of two time points, joined by 2,000 directed edges. No
  # edge passes over a node, but ordering the two time points compares every
  # pair of the edges between them, and the refinement counts the crossings
  # of every pair and measures every edge against every node: refining the
  # layout took about twice as long as a saturated DAG of 11 time points of
  # 5 while it weighed under the limit
  skip_if_slow()
  edges <- two_time_point_edges(361, 2000, seed = 41)
  expect_gt(guard_work(edges), max_layout_work)
  guarded <- expect_guarded_layout(edges)
  expect_identical(
    guarded,
    compute_time_ordered_layout(edges, force_y = FALSE)
  )

  # Two time points of 200 joined by 1,000 edges are refined in less time
  # than the saturated DAG
  expect_lt(
    guard_work(two_time_point_edges(200, 1000, seed = 5)),
    max_layout_work
  )
})

test_that("the size guard weighs the ordering of small time points by its matrix count", {
  # Two time points of 60 joined by 2,400 edges: the ordering counts their
  # crossings from a 60 by 60 table of the edges rather than pair by pair,
  # so the 5.76 million pairs of edges weigh as the table's 64,800 steps do
  edges <- two_time_point_edges(60, 2400, seed = 27)
  layer_assign <- longest_path_layers(edges)
  directed <- split_edge_types(edges)$directed
  table_steps <- 60 * 60 * 120 / 8
  expect_lt(table_steps, 2400^2)
  expect_equal(count_ordering_pairs(directed, layer_assign), table_steps)
  expect_equal(
    guard_work(edges),
    2400^2 / 300 + table_steps / 130 + 2400 * 120 / 200 + 30 * 120
  )
  expect_lt(guard_work(edges), max_layout_work)
  # Weighed pair by pair, the ordering would take the DAG past the limit
  expect_gt(
    guard_work(edges) - table_steps / 130 + 2400^2 / 130,
    max_layout_work
  )
})

# Performance ------------------------------------------------------------------

test_that("order_layers reaches interactive speed on large_epi", {
  skip_on_cran()
  skip_on_ci()
  # Opt-in pin; see the header comment for the GGDAG_RUN_PERF_TESTS contract.
  skip_if(
    Sys.getenv("GGDAG_RUN_PERF_TESTS") == "",
    "GGDAG_RUN_PERF_TESTS is not set"
  )
  skip_if_not_installed("bench")

  edges <- canonical_dag_edges(canonical_dag_specs$large_epi)
  inputs <- canonical_ordering_inputs(edges)

  timing <- bench::mark(
    canonical_order_layers(inputs),
    iterations = 10,
    filter_gc = FALSE,
    memory = FALSE
  )
  expect_lt(as.numeric(timing$median), 0.040)
})

test_that("compute_time_ordered_layout reaches interactive speed on large_epi", {
  skip_on_cran()
  skip_on_ci()
  # Opt-in pin; see the header comment for the GGDAG_RUN_PERF_TESTS contract.
  skip_if(
    Sys.getenv("GGDAG_RUN_PERF_TESTS") == "",
    "GGDAG_RUN_PERF_TESTS is not set"
  )
  skip_if_not_installed("bench")

  edges <- canonical_dag_edges(canonical_dag_specs$large_epi)

  timing <- bench::mark(
    compute_time_ordered_layout(edges),
    iterations = 10,
    filter_gc = FALSE,
    memory = FALSE
  )
  expect_lt(as.numeric(timing$median), 0.100)
})

test_that("compute_time_ordered_layout refines an 80-node DAG within a second", {
  skip_on_cran()
  skip_on_ci()
  # Opt-in pin; see the header comment for the GGDAG_RUN_PERF_TESTS contract.
  skip_if(
    Sys.getenv("GGDAG_RUN_PERF_TESTS") == "",
    "GGDAG_RUN_PERF_TESTS is not set"
  )
  skip_if_not_installed("bench")

  edges <- random_layout_edges(80, 0.05, seed = 1)
  expect_no_message(
    compute_time_ordered_layout(edges),
    class = "ggdag_layout_size_guard"
  )

  timing <- bench::mark(
    compute_time_ordered_layout(edges),
    iterations = 3,
    filter_gc = FALSE,
    memory = FALSE
  )
  expect_lt(as.numeric(timing$median), 1)
})

test_that("compute_time_ordered_layout refines a 150-node DAG within 3 seconds", {
  skip_on_cran()
  skip_on_ci()
  # Opt-in pin; see the header comment for the GGDAG_RUN_PERF_TESTS contract.
  skip_if(
    Sys.getenv("GGDAG_RUN_PERF_TESTS") == "",
    "GGDAG_RUN_PERF_TESTS is not set"
  )
  skip_if_not_installed("bench")

  edges <- random_layout_edges(150, 0.03, seed = 1)
  expect_no_message(
    compute_time_ordered_layout(edges),
    class = "ggdag_layout_size_guard"
  )

  timing <- bench::mark(
    compute_time_ordered_layout(edges),
    iterations = 3,
    filter_gc = FALSE,
    memory = FALSE
  )
  expect_lt(as.numeric(timing$median), 3)
})

test_that("compute_time_ordered_layout refines two time points of 60 joined by 2,400 edges within 3 seconds", {
  skip_on_cran()
  skip_on_ci()
  # Opt-in pin; see the header comment for the GGDAG_RUN_PERF_TESTS contract.
  skip_if(
    Sys.getenv("GGDAG_RUN_PERF_TESTS") == "",
    "GGDAG_RUN_PERF_TESTS is not set"
  )
  skip_if_not_installed("bench")

  # No edge passes over a node, so the time goes to ordering the two time
  # points and to counting the crossings of the edges between them
  pairs <- expand.grid(
    name = paste0("a", 1:60),
    to = paste0("b", 1:60),
    stringsAsFactors = FALSE
  )
  edges <- pairs[withr::with_seed(27, sample(nrow(pairs), 2400)), ]
  edges <- rbind(
    edges,
    data.frame(name = paste0("b", 1:60), to = NA_character_)
  )
  expect_no_message(
    compute_time_ordered_layout(edges),
    class = "ggdag_layout_size_guard"
  )

  timing <- bench::mark(
    compute_time_ordered_layout(edges),
    iterations = 3,
    filter_gc = FALSE,
    memory = FALSE
  )
  expect_lt(as.numeric(timing$median), 3)
})

test_that("order_layers orders two layers of 250 nodes within a second", {
  skip_on_cran()
  skip_on_ci()
  # Opt-in pin; see the header comment for the GGDAG_RUN_PERF_TESTS contract.
  skip_if(
    Sys.getenv("GGDAG_RUN_PERF_TESTS") == "",
    "GGDAG_RUN_PERF_TESTS is not set"
  )
  skip_if_not_installed("bench")

  left <- paste0("s", seq_len(250))
  right <- paste0("t", seq_len(250))
  edges <- unique(data.frame(
    name = rep(left, each = 2),
    to = withr::with_seed(1, sample(right, 500, replace = TRUE)),
    stringsAsFactors = FALSE
  ))
  layer_assign <- stats::setNames(rep(0:1, each = 250), c(left, right))

  timing <- bench::mark(
    order_layers(list(left, right), edges, layer_assign),
    iterations = 3,
    filter_gc = FALSE,
    memory = FALSE
  )
  expect_lt(as.numeric(timing$median), 1)
})

test_that("count_node_edge_overlaps measures 2,000 straight edges against 722 nodes within a quarter of a second", {
  skip_on_cran()
  skip_on_ci()
  # Opt-in pin; see the header comment for the GGDAG_RUN_PERF_TESTS contract.
  skip_if(
    Sys.getenv("GGDAG_RUN_PERF_TESTS") == "",
    "GGDAG_RUN_PERF_TESTS is not set"
  )
  skip_if_not_installed("bench")

  edges <- two_time_point_edges(361, 2000, seed = 41)
  layout <- compute_time_ordered_layout(edges, force_y = FALSE)
  coords <- data.frame(
    name = layout$name,
    x = layout$x * 180,
    y = layout$y * 85,
    stringsAsFactors = FALSE
  )

  timing <- bench::mark(
    count_node_edge_overlaps(coords, edges, 26),
    iterations = 5,
    filter_gc = FALSE,
    memory = FALSE
  )
  expect_lt(as.numeric(timing$median), 0.25)
})
