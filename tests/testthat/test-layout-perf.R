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
# The size guard tests always run. A DAG with too many long edges passing over
# too many nodes skips the force simulation and the greedy correction, so it is
# laid out in well under a second rather than in minutes; the guard test caps
# its own run time so that losing the guard fails the test instead of stalling
# the suite.
#
# The performance tests are opt-in: they run only when the environment
# variable GGDAG_RUN_PERF_TESTS is set to a non-empty value, for example
#   GGDAG_RUN_PERF_TESTS=1 Rscript -e 'devtools::test(filter = "layout-perf")'
# They pin interactive speed on large_epi, the largest canonical DAG:
# order_layers() under 40 ms and compute_time_ordered_layout() under 100 ms
# (median over bench::mark() iterations). They also pin the refined layout of
# seeded random DAGs of 80 and 150 nodes under 1 and 3 seconds, and the
# ordering of two layers of 250 nodes each under a second.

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

# Size guard -------------------------------------------------------------------

test_that("a DAG too large to refine is spaced evenly, quickly, with a message", {
  # 300 nodes and about 700 edges: refining this layout took over three
  # minutes before the guard
  edges <- random_layout_edges(300, 0.015, seed = 1)

  setTimeLimit(elapsed = 30, transient = TRUE)
  on.exit(setTimeLimit(elapsed = Inf), add = TRUE)
  expect_message(
    guarded <- compute_time_ordered_layout(edges),
    "too large",
    class = "ggdag_layout_size_guard"
  )
  setTimeLimit(elapsed = Inf)

  expect_identical(
    guarded,
    compute_time_ordered_layout(edges, force_y = FALSE)
  )
})

test_that("the size guard leaves the canonical DAGs refined", {
  for (nm in names(canonical_dag_specs)) {
    edges <- canonical_dag_edges(canonical_dag_specs[[nm]])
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
    filter_gc = FALSE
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
    filter_gc = FALSE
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
    filter_gc = FALSE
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
    filter_gc = FALSE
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
    filter_gc = FALSE
  )
  expect_lt(as.numeric(timing$median), 1)
})
