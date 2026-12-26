test_that("is_acyclic() correctly identifies acyclic graphs", {
  # Acyclic DAG
  dag1 <- dagify(y ~ x + z, x ~ z)
  expect_true(is_acyclic(dag1))

  # Cyclic graph
  dag2 <- dagitty::dagitty("dag { x -> y -> z -> x }")
  expect_false(is_acyclic(dag2))

  # Works with tidy_dagitty
  tidy_dag <- tidy_dagitty(dag1)
  expect_true(is_acyclic(tidy_dag))
})

# A random graph over `n` nodes: each pair is joined with probability `p`
# by an edge whose kind and direction are drawn at random, so cycles of
# directed edges arise as well as bidirected and undirected edges.
random_mixed_graph <- function(n, p, seed) {
  withr::with_seed(seed, {
    nodes <- paste0("v", seq_len(n))
    edges <- character(0)
    for (i in seq_len(n - 1)) {
      for (j in (i + 1):n) {
        if (stats::runif(1) < p) {
          ends <- sample(nodes[c(i, j)])
          kind <- sample(c("->", "->", "->", "<->", "--"), 1)
          edges <- c(edges, paste(ends[1], kind, ends[2]))
        }
      }
    }
    dagitty::dagitty(
      paste0("dag { ", paste(c(nodes, edges), collapse = " ; "), " }")
    )
  })
}

test_that("is_acyclic() agrees with dagitty::isAcyclic()", {
  skip_if_slow()
  for (seed in 1:150) {
    graph <- random_mixed_graph(sample(2:12, 1), 0.35, seed)
    expect_identical(
      is_acyclic(graph),
      dagitty::isAcyclic(graph),
      label = paste("is_acyclic() of graph", seed)
    )
  }
  # Directed-only graphs, ordered and shuffled, so that both acyclic and
  # cyclic ones are checked
  for (seed in 1:50) {
    graph <- withr::with_seed(seed, {
      n <- sample(3:10, 1)
      nodes <- paste0("v", seq_len(n))
      pairs <- t(utils::combn(nodes, 2))
      pairs <- pairs[stats::runif(nrow(pairs)) < 0.4, , drop = FALSE]
      flip <- stats::runif(nrow(pairs)) < (seed %% 2) * 0.2
      pairs[flip, ] <- pairs[flip, 2:1]
      arrows <- if (nrow(pairs) > 0) paste(pairs[, 1], "->", pairs[, 2])
      dagitty::dagitty(
        paste0("dag { ", paste(c(nodes, arrows), collapse = " ; "), " }")
      )
    })
    expect_identical(
      is_acyclic(graph),
      dagitty::isAcyclic(graph),
      label = paste("is_acyclic() of directed graph", seed)
    )
  }
})

test_that("is_acyclic() is quick on a densely joined DAG", {
  # Every node of each of 14 time points of 3 points at every node of every
  # later time point: dagitty::isAcyclic() takes about a minute here
  tiers <- lapply(seq_len(14), function(i) paste0("t", i, "_", 1:3))
  edges <- unlist(lapply(seq_len(13), function(i) {
    outer(tiers[[i]], unlist(tiers[(i + 1):14]), paste, sep = " -> ")
  }))
  dag <- dagitty::dagitty(paste0(
    "dag { ",
    paste(edges, collapse = " ; "),
    " }"
  ))

  setTimeLimit(elapsed = 10, transient = TRUE)
  on.exit(setTimeLimit(elapsed = Inf), add = TRUE)
  expect_true(is_acyclic(dag))
  dag <- dagitty::dagitty(paste0(
    "dag { ",
    paste(c(edges, "t14_1 -> t1_1"), collapse = " ; "),
    " }"
  ))
  expect_false(is_acyclic(dag))
  setTimeLimit(elapsed = Inf)
})

test_that("the cycle check tidying makes is quick on a densely joined DAG", {
  # As above: dagitty::isAcyclic() takes about a minute on this DAG
  tiers <- lapply(seq_len(14), function(i) paste0("t", i, "_", 1:3))
  edges <- unlist(lapply(seq_len(13), function(i) {
    outer(tiers[[i]], unlist(tiers[(i + 1):14]), paste, sep = " -> ")
  }))
  dag <- dagitty::dagitty(paste0(
    "dag { ",
    paste(edges, collapse = " ; "),
    " }"
  ))

  setTimeLimit(elapsed = 10, transient = TRUE)
  on.exit(setTimeLimit(elapsed = Inf), add = TRUE)
  expect_no_warning(check_acyclic(dag))
  setTimeLimit(elapsed = Inf)
})

test_that("is_acyclic() is quick on a long chain", {
  # Peeling the nodes round by round took a round per node of a chain
  skip_if_slow()
  nodes <- paste0("c", 1:20000)
  dag <- dagitty::dagitty(paste0(
    "dag { ",
    paste(nodes[-20000], "->", nodes[-1], collapse = " ; "),
    " }"
  ))
  # Processor time, so a loaded machine does not count against the check
  setTimeLimit(cpu = 5, transient = TRUE)
  on.exit(setTimeLimit(cpu = Inf), add = TRUE)
  expect_true(is_acyclic(dag))
  setTimeLimit(cpu = Inf)
})

test_that("tidy_dagitty() still warns about a cycle, naming it", {
  dag <- dagitty::dagitty("dag { x -> y ; y -> z ; z -> x ; z <-> q }")
  expect_warning(
    tidy_dagitty(dag),
    "Cycle detected",
    class = "ggdag_cyclic_warning"
  )
})

test_that("is_adjustment_set() correctly identifies valid adjustment sets", {
  dag <- dagify(
    y ~ x + z,
    x ~ z,
    exposure = "x",
    outcome = "y"
  )

  # Valid adjustment set
  expect_true(is_adjustment_set(dag, "z"))

  # Empty set is not valid in this case
  expect_false(is_adjustment_set(dag, character(0)))

  # Can specify exposure and outcome explicitly
  expect_true(is_adjustment_set(dag, "z", exposure = "x", outcome = "y"))
})

test_that("is_d_separated() and is_d_connected() work correctly", {
  # Create a simple collider structure for clear d-separation
  dag <- dagify(
    m ~ x,
    m ~ y,
    exposure = "x",
    outcome = "y"
  )

  # x and y are d-separated (no conditioning)
  expect_true(is_d_separated(dag, "x", "y", character(0)))
  expect_false(is_d_connected(dag, "x", "y", character(0)))

  # x and y are d-connected when conditioning on collider m
  expect_false(is_d_separated(dag, "x", "y", "m"))
  expect_true(is_d_connected(dag, "x", "y", "m"))

  # Test with NULL from/to (should use exposure/outcome)
  expect_true(is_d_separated(dag, controlling_for = character(0)))

  # Test error when no exposure/outcome
  dag_no_exp <- dagify(m ~ x, m ~ y)
  expect_error(
    is_d_separated(dag_no_exp, controlling_for = "z"),
    class = "ggdag_error"
  )
})

test_that("is_exogenous() correctly identifies exogenous variables", {
  dag <- dagify(y ~ x + z, x ~ z)

  # z has no parents, so it's exogenous
  expect_true(is_exogenous(dag, "z"))

  # x and y have parents, so they're not exogenous
  expect_false(is_exogenous(dag, "x"))
  expect_false(is_exogenous(dag, "y"))

  # Test with invalid node
  expect_error(is_exogenous(dag, "invalid"))
})

test_that("is_instrumental() correctly identifies instrumental variables", {
  # Classic IV example
  dag <- dagitty::dagitty("dag { i -> x -> y ; x <-> y }")
  dagitty::exposures(dag) <- "x"
  dagitty::outcomes(dag) <- "y"

  expect_true(is_instrumental(dag, "i"))
  expect_false(is_instrumental(dag, "x"))
  expect_false(is_instrumental(dag, "y"))
})

test_that("is_instrumental() excludes conditioning-set variables", {
  # dagitty reports `z` as an instrument conditional on `w`, so `w` belongs to
  # the conditioning set rather than being an instrument itself
  dag <- dagify(
    y ~ x + u + w,
    x ~ z + u + w,
    z ~ w,
    exposure = "x",
    outcome = "y",
    latent = "u"
  )

  expect_true(is_instrumental(dag, "z"))
  expect_false(is_instrumental(dag, "w"))

  # an unconditional instrument is unaffected
  unconditional <- dagitty::dagitty("dag { i -> x -> y ; x <-> y }")
  dagitty::exposures(unconditional) <- "x"
  dagitty::outcomes(unconditional) <- "y"
  expect_true(is_instrumental(unconditional, "i"))
})

test_that("is_instrumental() raises a classed error without one exposure and one outcome", {
  no_endpoints <- dagify(y ~ x + i, x ~ i)
  expect_error(
    is_instrumental(no_endpoints, "i"),
    class = "ggdag_missing_error"
  )

  two_exposures <- dagify(
    y ~ x1 + x2,
    x1 ~ i,
    x2 ~ i,
    exposure = c("x1", "x2"),
    outcome = "y"
  )
  expect_error(
    is_instrumental(two_exposures, "i"),
    class = "ggdag_missing_error"
  )

  # endpoints supplied as arguments still work
  iv_dag <- dagitty::dagitty("dag { i -> x -> y ; x <-> y }")
  expect_true(is_instrumental(iv_dag, "i", exposure = "x", outcome = "y"))
})

test_that("is_adjustment_set() raises a classed error when exposure/outcome are unset", {
  dag <- dagify(y ~ x + z, x ~ z)

  expect_error(
    is_adjustment_set(dag, "z"),
    class = "ggdag_missing_error"
  )

  # endpoints supplied as arguments, or set in the DAG, still work
  expect_true(is_adjustment_set(dag, "z", exposure = "x", outcome = "y"))
  expect_true(is_adjustment_set(
    dagify(y ~ x + z, x ~ z, exposure = "x", outcome = "y"),
    "z"
  ))
})

test_that("an NA endpoint is treated as unset", {
  dag <- dagify(y ~ x + z, x ~ z)

  expect_error(
    is_adjustment_set(dag, "z", exposure = NA, outcome = "y"),
    class = "ggdag_missing_error"
  )
  expect_error(
    is_adjustment_set(dag, "z", exposure = c("x", NA), outcome = "y"),
    class = "ggdag_missing_error"
  )
  expect_error(
    is_instrumental(dag, "z", exposure = "x", outcome = NA),
    class = "ggdag_missing_error"
  )
  expect_ggdag_error(is_adjustment_set(dag, "z", exposure = NA, outcome = "y"))
})

test_that("endpoint guards in the is_*() family are informative", {
  no_endpoints <- dagify(y ~ x + i, x ~ i)
  two_exposures <- dagify(
    y ~ x1 + x2,
    x1 ~ i,
    x2 ~ i,
    exposure = c("x1", "x2"),
    outcome = "y"
  )

  expect_ggdag_error(is_instrumental(no_endpoints, "i"))
  expect_ggdag_error(is_instrumental(two_exposures, "i"))
  expect_ggdag_error(is_adjustment_set(dagify(y ~ x + z, x ~ z), "z"))
})

test_that("variable status functions work correctly", {
  dag <- dagify(
    y ~ x + z,
    x ~ z,
    exposure = "x",
    outcome = "y",
    latent = "z"
  )

  # Test is_exposure()
  expect_true(is_exposure(dag, "x"))
  expect_false(is_exposure(dag, "y"))
  expect_false(is_exposure(dag, "z"))

  # Test is_outcome()
  expect_false(is_outcome(dag, "x"))
  expect_true(is_outcome(dag, "y"))
  expect_false(is_outcome(dag, "z"))

  # Test is_latent()
  expect_false(is_latent(dag, "x"))
  expect_false(is_latent(dag, "y"))
  expect_true(is_latent(dag, "z"))
})

test_that("node relationship functions work correctly", {
  dag <- dagify(
    y ~ x + z,
    x ~ z,
    m ~ x
  )

  # Test is_parent()
  expect_true(is_parent(dag, "z", "x"))
  expect_true(is_parent(dag, "x", "y"))
  expect_false(is_parent(dag, "y", "x"))

  # Test is_child()
  expect_true(is_child(dag, "x", "z"))
  expect_true(is_child(dag, "y", "x"))
  expect_false(is_child(dag, "x", "y"))

  # Test is_ancestor()
  expect_true(is_ancestor(dag, "z", "y")) # z -> x -> y
  expect_true(is_ancestor(dag, "z", "m")) # z -> x -> m
  expect_false(is_ancestor(dag, "y", "z"))

  # Test is_descendant()
  expect_true(is_descendant(dag, "y", "z"))
  expect_true(is_descendant(dag, "m", "z"))
  expect_false(is_descendant(dag, "z", "y"))

  # Test is_adjacent()
  expect_true(is_adjacent(dag, "x", "y"))
  expect_true(is_adjacent(dag, "y", "x")) # adjacency is symmetric
  expect_true(is_adjacent(dag, "z", "y"))
  expect_false(is_adjacent(dag, "z", "m"))
})

test_that("functions handle tidy_dagitty objects", {
  dag <- dagify(
    m ~ x,
    m ~ y,
    exposure = "x",
    outcome = "y"
  )
  tidy_dag <- tidy_dagitty(dag)

  # All functions should work with tidy_dagitty
  expect_true(is_acyclic(tidy_dag))
  expect_true(is_d_separated(tidy_dag, "x", "y", character(0)))
  expect_true(is_exposure(tidy_dag, "x"))
  expect_true(is_outcome(tidy_dag, "y"))
  expect_false(is_parent(tidy_dag, "x", "y"))
  expect_false(is_ancestor(tidy_dag, "x", "y"))
  expect_true(is_adjacent(tidy_dag, "x", "m"))
})

test_that("controlling_for accepts different formats", {
  # Simple collider structure
  dag <- dagify(m ~ x, m ~ y, exposure = "x", outcome = "y")

  # Character vector
  expect_false(is_d_separated(dag, controlling_for = "m"))
  expect_false(is_d_separated(dag, controlling_for = c("m")))

  # List format
  expect_false(is_d_separated(dag, controlling_for = list("m")))

  # NULL/empty (should be d-separated without conditioning)
  expect_true(is_d_separated(dag, controlling_for = NULL))
  expect_true(is_d_separated(dag, controlling_for = character(0)))
})

test_that("is_d_*() accept the documented `list(c(...))` format", {
  dag <- dagify(m ~ x + y, m2 ~ x + y)

  # conditioning on both colliders opens the path between x and y
  expect_false(is_d_separated(
    dag,
    "x",
    "y",
    controlling_for = list(c("m", "m2"))
  ))
  expect_true(is_d_connected(
    dag,
    "x",
    "y",
    controlling_for = list(c("m", "m2"))
  ))

  expect_equal(
    is_d_separated(dag, "x", "y", controlling_for = list(c("m", "m2"))),
    is_d_separated(dag, "x", "y", controlling_for = c("m", "m2"))
  )
  expect_equal(
    is_d_connected(dag, "x", "y", controlling_for = list(c("m", "m2"))),
    is_d_connected(dag, "x", "y", controlling_for = c("m", "m2"))
  )

  # repeated names in the list collapse to one conditioning set
  expect_false(
    is_d_separated(dag, "x", "y", controlling_for = list(c("m", "m"), "m2"))
  )
})

test_that("is_d_*() raise a classed error for nodes not in the DAG", {
  dag <- dagify(m ~ x + y)

  expect_error(
    is_d_separated(dag, "x", "nope"),
    class = "ggdag_missing_nodes_error"
  )
  expect_error(
    is_d_connected(dag, "x", "nope"),
    class = "ggdag_missing_nodes_error"
  )
  expect_error(
    is_d_separated(dag, "nope", "y"),
    class = "ggdag_missing_nodes_error"
  )
  expect_error(
    is_d_separated(dag, "x", "y", controlling_for = "nope"),
    class = "ggdag_missing_nodes_error"
  )
  expect_error(
    is_d_separated(dag, "x", "y", controlling_for = list(c("m", "nope"))),
    class = "ggdag_missing_nodes_error"
  )
})

test_that("is_d_*() name the offending argument when a node is missing", {
  dag <- dagify(m ~ x + y)

  expect_ggdag_error(is_d_separated(dag, "x", "nope"))
  expect_ggdag_error(is_d_connected(dag, "nope", "y"))
  expect_ggdag_error(
    is_d_separated(dag, "x", "y", controlling_for = list(c("m", "nope")))
  )
})
