test_that("tidied dags are in good shape", {
  .mag <- dagitty::dagitty("mag{ x<-> y }")
  expect_ggdag_error(
    tidy_dagitty(.mag)
  )
  tidy_dag <- dagify(y ~ x + z, x ~ z) |> tidy_dagitty()
  expect_true(dagitty::is.dagitty(pull_dag(tidy_dag)))
  expect_true(dplyr::is.tbl(pull_dag_data(tidy_dag)))
  dag_col_names <- names(pull_dag_data(tidy_dag))
  expected_names <- c(
    "x",
    "y",
    "xend",
    "yend",
    "name",
    "direction",
    "to"
  )
  expect_true(all(expected_names %in% dag_col_names))
  # circular should not be present for non-circular layouts (issue #119)
  expect_false("circular" %in% dag_col_names)
  expect_equal(unique(pull_dag_data(tidy_dag)$name), c("x", "y", "z"))
  expect_equal(
    pull_dag_data(tidy_dag)$direction,
    factor(c("->", NA, "->", "->"), levels = c(c("->", "<->", "--")))
  )
  expect_true(is.numeric(pull_dag_data(tidy_dag)$x))
  expect_true(is.numeric(pull_dag_data(tidy_dag)$y))
})

test_that("circular column is present only when needed", {
  # Non-circular layout should not have circular column
  tidy_dag <- dagify(y ~ x + z, x ~ z) |> tidy_dagitty()
  expect_false("circular" %in% names(pull_dag_data(tidy_dag)))

  # Linear circular layout should have circular column
  tidy_dag_circular <- dagify(y ~ x + z, x ~ z) |>
    tidy_dagitty(layout = "linear", circular = TRUE)
  expect_true("circular" %in% names(pull_dag_data(tidy_dag_circular)))
  expect_true(all(pull_dag_data(tidy_dag_circular)$circular))
})

test_that("nodes without edges are captured correctly", {
  # pin the layout so the node order does not depend on the global option
  .dagitty <- dagitty::dagitty(
    "dag {
  x -> y
  z
  }"
  )

  x <- tidy_dagitty(.dagitty, layout = "nicely")
  expect_identical(pull_dag_data(x)$name, c("x", "y", "z"))
})

test_that("`as_tidy_dagitty()` returns correct objects", {
  expect_ggdag_error(
    as_tidy_dagitty(data.frame())
  )

  df_dag <- data.frame(name = c("c", "c", "x"), to = c("x", "y", "y")) |>
    as_tidy_dagitty(seed = 1234, layout = "time_ordered")
  expect_true(is.tidy_dagitty(df_dag))
  expect_true(dagitty::is.dagitty(pull_dag(df_dag)))
  expect_true(dplyr::is.tbl(pull_dag_data(df_dag)))

  # `as_tidy_dagitty()` is the same for `dagitty` objects
  .dag <- dagify(y ~ x + z, x ~ z)
  v1_dag <- tidy_dagitty(.dag, seed = 1234)
  v2_dag <- as_tidy_dagitty(.dag, seed = 1234)
  expect_equal(v1_dag, v2_dag)
})

test_that("`as_tidy_dagitty()` works with other configurations", {
  .df <- data.frame(
    name = c("c", "c", "x"),
    to = c("x", "y", "y"),
    x = 1,
    y = 1,
    xend = 1,
    yend = 1
  )

  df_dag <- .df |>
    as_tidy_dagitty(seed = 1234)

  expect_true(is.tidy_dagitty(df_dag))
  expect_true(dagitty::is.dagitty(pull_dag(df_dag)))
  expect_true(dplyr::is.tbl(pull_dag_data(df_dag)))

  .df <- dplyr::full_join(
    .df,
    data.frame(
      name = c("x", "y", "c"),
      status = c("exposure", "outcome", "latent"),
      adjusted = c("unadjusted", "unadjusted", "adjusted")
    ),
    by = "name"
  ) |>
    dplyr::mutate(x = 1, y = 1, xend = 1, yend = 1)

  status_dag <- as_tidy_dagitty(.df) |> pull_dag()
  expect_identical(dagitty::exposures(status_dag), "x")
  expect_identical(dagitty::outcomes(status_dag), "y")
  expect_identical(dagitty::latents(status_dag), "c")
  expect_identical(dagitty::adjustedNodes(status_dag), "c")
})

test_that("list is correctly converted to a saturated, time-ordered DAG", {
  withr::local_seed(1234)
  node_groups <- list(c("x1", "x2"), c("y1", "y2"), "z")
  dag <- as_tidy_dagitty(node_groups)
  expect_s3_class(dag, "tidy_dagitty")
  expect_equal(nrow(pull_dag_data(dag)), 9)
  coords_df <- pull_dag_data(dag) |>
    dplyr::distinct(name, .keep_all = TRUE)
  pull_coords <- function(.n) {
    unname(dplyr::filter(coords_df, name == .n)$x)
  }
  expect_equal(pull_coords("x1"), 1)
  expect_equal(pull_coords("x2"), 1)
  expect_equal(pull_coords("y1"), 2)
  expect_equal(pull_coords("y2"), 2)
  expect_equal(pull_coords("z"), 3)
  p1 <- ggdag(dag)
  expect_doppelganger("List creates saturated, ordered DAG", p1)
})


test_that("Forbidden layouts error", {
  expect_ggdag_error(
    tidy_dagitty(dagify(y ~ x + z, x ~ z), layout = "dendogram")
  )
})

test_that("the real dendrogram layout is forbidden too", {
  expect_error(
    tidy_dagitty(dagify(y ~ x + z, x ~ z), layout = "dendrogram"),
    class = "ggdag_error"
  )
  expect_ggdag_error(
    tidy_dagitty(dagify(y ~ x + z, x ~ z), layout = "dendrogram")
  )
})

test_that("as_tidy_dagitty() forbids the dendrogram layout", {
  edges_df <- data.frame(name = c("x", "z", "z"), to = c("y", "x", "y"))
  expect_error(
    as_tidy_dagitty(edges_df, layout = "dendrogram"),
    class = "ggdag_error"
  )
})

test_that("igraph attribute does not hitchhike onto tidy dag", {
  td <- tidy_dagitty(dagify(y ~ x + z, x ~ z))
  expect_null(attr(pull_dag_data(td), "graph"))
})

test_that("DAGs with no edges are handled correctly (issue #159)", {
  # Create a DAG with no edges
  no_edge_dag <- dagitty::dagitty(
    "dag {
    x1
    x2
    x3
    x4
    x5
  }"
  )

  # This should not throw an error
  expect_no_error(tidy_no_edge_dag <- tidy_dagitty(no_edge_dag))

  # Check that the result is a valid tidy_dagitty object
  expect_true(is.tidy_dagitty(tidy_no_edge_dag))

  # Check that all nodes are present
  dag_data <- pull_dag_data(tidy_no_edge_dag)
  expect_equal(sort(unique(dag_data$name)), c("x1", "x2", "x3", "x4", "x5"))

  # Check that no edges exist (all 'to' values should be NA)
  expect_true(all(is.na(dag_data$to)))

  # Check that coordinates were generated
  expect_true(!anyNA(dag_data$x))
  expect_true(!anyNA(dag_data$y))
})

test_that("as_tidy_dagitty preserves edge direction from data frame (issue #177)", {
  # Test case from issue #177
  dag <- data.frame(name = c("c", "c", "x"), to = c("x", "y", "y")) |>
    as_tidy_dagitty()

  # Extract the data and dagitty object
  dag_data <- pull_dag_data(dag)
  dag_obj <- pull_dag(dag)

  # The data frame should show edges in the correct direction
  # c -> x, c -> y, x -> y
  edges <- dag_data |>
    dplyr::filter(!is.na(to)) |>
    dplyr::select(name, to, direction)

  expect_equal(edges$name, c("c", "c", "x"))
  expect_equal(edges$to, c("x", "y", "y"))
  expect_equal(as.character(edges$direction), c("->", "->", "->"))

  # The dagitty object should also have the same edges
  # We can check this by converting back to string representation
  dag_string <- as.character(dag_obj)

  # The DAG should contain these edges in the correct direction
  expect_true(grepl("c -> x", dag_string))
  expect_true(grepl("c -> y", dag_string))
  expect_true(grepl("x -> y", dag_string))

  # It should NOT contain reversed edges
  expect_false(grepl("x -> c", dag_string))
  expect_false(grepl("y -> c", dag_string))
  expect_false(grepl("y -> x", dag_string))
})

expect_function_produces_name <- function(tidy_dag, column) {
  .df <- pull_dag_data(tidy_dag)
  expect_true(all(column %in% names(.df)))
}

test_that("node functions produce correct columns", {
  skip_if_slow()
  tidy_dag <- dagify(y ~ x + z, x ~ z) |> tidy_dagitty()
  expect_function_produces_name(node_ancestors(tidy_dag, "y"), "ancestor")
  expect_function_produces_name(node_children(tidy_dag, "z"), "children")
  expect_function_produces_name(node_collider(tidy_dag), "colliders")
  expect_function_produces_name(
    node_dconnected(tidy_dag, "x", "y"),
    "d_relationship"
  )
  expect_function_produces_name(
    node_dconnected(tidy_dag, "x", "y", controlling_for = "z"),
    c("adjusted", "d_relationship")
  )
  expect_function_produces_name(node_descendants(tidy_dag, "z"), "descendant")
  expect_function_produces_name(
    node_drelationship(tidy_dag, "x", "y"),
    "d_relationship"
  )
  expect_function_produces_name(
    node_dseparated(tidy_dag, "x", "y"),
    "d_relationship"
  )
  expect_function_produces_name(node_equivalent_class(tidy_dag), "reversable")
  expect_function_produces_name(node_equivalent_dags(tidy_dag), "dag")
  expect_function_produces_name(node_exogenous(tidy_dag), "exogenous")
  expect_function_produces_name(
    node_instrumental(
      tidy_dag,
      exposure = "x",
      outcome = "y"
    ),
    "instrumental"
  )
  expect_function_produces_name(node_parents(tidy_dag, "z"), "parent")
  expect_function_produces_name(node_status(tidy_dag), "status")
})

test_that("`as_tibble()` and friends convert data frames", {
  tidy_dag <- dagify(y ~ x + z, x ~ z) |> tidy_dagitty()
  df_dag1 <- dplyr::as_tibble(tidy_dag)
  expect_true(dplyr::is.tbl(df_dag1))

  # all other friends deprecated!
})

test_that("coordinate conversion functions work forward and backwards", {
  coords <- list(
    x = c(A = 1, B = 2, D = 3, C = 3, F = 3, E = 4, G = 5, H = 5, I = 5),
    y = c(A = 0, B = 0, D = 1, C = 0, F = -1, E = 0, G = 1, H = 0, I = -1)
  )
  coord_df <- coords2df(coords)
  expect_true(is.data.frame(coord_df))
  expect_length(coord_df, 3)
  expect_equal(nrow(coord_df), length(coords$x))
  expect_equal(coords, coords2list(coord_df))
})

test_that("coords2df() reads the list names rather than the element order", {
  coords <- list(y = c(A = 10, B = 20), x = c(A = 1, B = 2))
  coord_df <- coords2df(coords)

  expect_equal(coord_df$x[coord_df$name == "A"], 1)
  expect_equal(coord_df$y[coord_df$name == "A"], 10)
  expect_equal(coord_df$x[coord_df$name == "B"], 2)
  expect_equal(coord_df$y[coord_df$name == "B"], 20)
})

test_that("coords2df() errors when the list is not named x and y", {
  unnamed <- list(c(A = 1, B = 2), c(A = 10, B = 20))

  expect_error(coords2df(unnamed), class = "ggdag_type_error")
  expect_ggdag_error(coords2df(unnamed))
})

test_that("tidy_dagitty warns about cyclic graphs", {
  # Skip on CI due to platform-dependent RNG differences in layout coordinates
  skip_on_ci()
  withr::local_seed(1234)
  # Use "nicely" layout; time_ordered can't handle cyclic graphs
  # Simple 2-node cycle
  cyclic_dag1 <- dagitty::dagitty("dag { A -> B -> A }")
  expect_ggdag_warning(
    tidy_dagitty(cyclic_dag1, layout = "nicely")
  )

  # Verify the warning message contains the cycle
  expect_warning(
    tidy_dagitty(cyclic_dag1, layout = "nicely"),
    regexp = "A -> B -> A"
  )

  # 3-node cycle
  cyclic_dag2 <- dagitty::dagitty("dag { X -> Y -> Z -> X }")
  expect_warning(
    tidy_dagitty(cyclic_dag2, layout = "nicely"),
    regexp = "X -> Y -> Z -> X"
  )

  # Self-loop
  cyclic_dag3 <- dagitty::dagitty("dag { A -> A }")
  expect_warning(
    tidy_dagitty(cyclic_dag3, layout = "nicely"),
    regexp = "A -> A"
  )

  # Complex graph with cycle
  cyclic_dag4 <- dagitty::dagitty("dag { A -> B -> C -> D -> B E -> F }")
  expect_warning(
    tidy_dagitty(cyclic_dag4, layout = "nicely"),
    regexp = "B -> C -> D -> B"
  )

  # No warning for acyclic graphs
  acyclic_dag <- dagitty::dagitty("dag { A -> B -> C }")
  expect_no_warning(tidy_dagitty(acyclic_dag, layout = "nicely"))

  # The warning should occur only once, not on subsequent operations
  expect_warning(
    tidy_cyclic <- tidy_dagitty(cyclic_dag1, layout = "nicely"),
    class = "ggdag_cyclic_warning"
  )
  # Operations on already tidied dag should not re-warn
  expect_no_warning(pull_dag(tidy_cyclic))
  expect_no_warning(pull_dag_data(tidy_cyclic))

  # Warning should propagate through if_not_tidy_dagitty
  expect_warning(
    expect_warning(
      dag_adjustment_sets(cyclic_dag1, exposure = "A", outcome = "B"),
      class = "ggdag_cyclic_warning"
    ),
    class = "ggdag_failed_to_close_backdoor_warning"
  )
})

test_that("as_tidy_dagitty() keeps isolated nodes in the data and the DAG", {
  df <- data.frame(name = c("a", "b", "c"), to = c("b", NA, NA))
  tidy_dag <- as_tidy_dagitty(df, seed = 42)
  dag_data <- pull_dag_data(tidy_dag)

  expect_setequal(unique(dag_data$name), c("a", "b", "c"))
  expect_setequal(names(pull_dag(tidy_dag)), c("a", "b", "c"))
  expect_false(anyNA(dag_data$x))
  expect_false(anyNA(dag_data$y))
})

test_that("visual: as_tidy_dagitty() renders isolated nodes", {
  withr::local_seed(1234)
  tidy_dag <- as_tidy_dagitty(
    data.frame(name = c("a", "b", "c"), to = c("b", NA, NA)),
    seed = 42
  )
  # a regression here must fail, not skip
  expect_true(setequal(unique(pull_dag_data(tidy_dag)$name), c("a", "b", "c")))
  expect_doppelganger("as_tidy_dagitty renders isolated nodes", ggdag(tidy_dag))
})

test_that("as_tidy_dagitty() keeps node names with spaces intact", {
  df <- data.frame(name = c("my var", "y"), to = c("y", NA))
  tidy_dag <- as_tidy_dagitty(df, seed = 42)

  expect_setequal(names(pull_dag(tidy_dag)), c("my var", "y"))
  expect_setequal(unique(pull_dag_data(tidy_dag)$name), c("my var", "y"))
})

test_that("as_tidy_dagitty() regenerates coordinates when only x and y are given", {
  df <- data.frame(
    name = c("c", "c", "x", "y"),
    to = c("x", "y", "y", NA),
    x = c(0, 0, 1, 2),
    y = c(1, 1, 0, 0)
  )

  expect_no_error(tidy_dag <- as_tidy_dagitty(df, seed = 1234))
  dag_data <- pull_dag_data(tidy_dag)

  expect_true(all(c("x", "y", "xend", "yend") %in% names(dag_data)))
  expect_false(any(c("xendend", "yendend") %in% names(dag_data)))

  node_coords <- dplyr::distinct(dag_data, name, x, y)
  edges <- dplyr::filter(dag_data, !is.na(to))
  expect_equal(edges$xend, node_coords$x[match(edges$to, node_coords$name)])
  expect_equal(edges$yend, node_coords$y[match(edges$to, node_coords$name)])
})

test_that("as_tidy_dagitty() accepts coords as a data frame", {
  edges_df <- data.frame(name = c("c", "c", "x"), to = c("x", "y", "y"))
  coords_df <- data.frame(
    name = c("c", "x", "y"),
    x = c(0, 1, 2),
    y = c(0, 1, 0)
  )

  from_df <- as_tidy_dagitty(edges_df, coords = coords_df, seed = 1234)
  from_list <- as_tidy_dagitty(
    edges_df,
    coords = coords2list(coords_df),
    seed = 1234
  )

  expect_equal(pull_dag_data(from_df), pull_dag_data(from_list))

  node_coords <- pull_dag_data(from_df) |>
    dplyr::distinct(name, x, y) |>
    dplyr::arrange(name)
  expect_equal(node_coords$x, c(0, 1, 2))
  expect_equal(node_coords$y, c(0, 1, 0))
})

test_that("tidy_dagitty() completes coordinates that cover only some nodes", {
  withr::local_seed(1234)
  # `z` has no coordinates
  dag <- dagify(
    y ~ x + z,
    x ~ z,
    coords = list(x = c(x = 0, y = 1), y = c(x = 0, y = 0))
  )

  expect_message(tidy_dag <- tidy_dagitty(dag))
  node_coords <- pull_dag_data(tidy_dag) |>
    dplyr::distinct(name, x, y)

  expect_setequal(node_coords$name, c("x", "y", "z"))
  expect_false(anyNA(node_coords$x))
  expect_false(anyNA(node_coords$y))
  # nodes with user coordinates keep the positions they were given
  expect_equal(node_coords$x[node_coords$name == "x"], 0)
  expect_equal(node_coords$y[node_coords$name == "x"], 0)
  expect_equal(node_coords$x[node_coords$name == "y"], 1)
  expect_equal(node_coords$y[node_coords$name == "y"], 0)
})

test_that("tidy_dagitty() informs on misspelled coordinate names", {
  withr::local_seed(1234)
  # `Y` is a typo for `y`, so `y` has no coordinates
  dag <- dagify(y ~ x, coords = list(x = c(x = 0, Y = 1), y = c(x = 0, Y = 0)))

  expect_message(tidy_dag <- tidy_dagitty(dag))
  node_coords <- pull_dag_data(tidy_dag) |>
    dplyr::distinct(name, x, y)

  expect_setequal(node_coords$name, c("x", "y"))
  expect_false(anyNA(node_coords$x))
  expect_false(anyNA(node_coords$y))
})

test_that("visual: partial coordinates are completed by the layout", {
  withr::local_seed(1234)
  dag <- dagify(
    y ~ x + z,
    x ~ z,
    coords = list(x = c(x = 0, y = 1), y = c(x = 0, y = 0))
  )
  tidy_dag <- suppressMessages(tidy_dagitty(dag))
  # a regression here must fail, not skip
  expect_false(anyNA(pull_dag_data(tidy_dag)$x))
  expect_doppelganger(
    "partial coordinates completed by layout",
    ggdag(tidy_dag)
  )
})

test_that("as_tidy_dagitty() completes partial coordinates under time_ordered", {
  withr::local_seed(1234)
  edges <- data.frame(name = c("a", "b", "c"), to = c("b", "c", NA))
  # `c` has no coordinates
  partial_coords <- list(x = c(a = 0, b = 1), y = c(a = 0, b = 1))

  expect_message(
    tidy_dag <- as_tidy_dagitty(
      edges,
      coords = partial_coords,
      layout = "time_ordered"
    )
  )

  node_coords <- pull_dag_data(tidy_dag) |>
    dplyr::distinct(name, x, y)

  expect_setequal(node_coords$name, c("a", "b", "c"))
  expect_false(anyNA(node_coords$x))
  expect_false(anyNA(node_coords$y))
  # nodes with user coordinates keep the positions they were given
  expect_equal(node_coords$x[node_coords$name == "a"], 0)
  expect_equal(node_coords$y[node_coords$name == "a"], 0)
  expect_equal(node_coords$x[node_coords$name == "b"], 1)
  expect_equal(node_coords$y[node_coords$name == "b"], 1)
})

test_that("as_tidy_dagitty() completes partial coordinates under the layout option", {
  withr::local_seed(1234)
  withr::local_options(ggdag.layout = "time_ordered")
  edges <- data.frame(name = c("a", "b", "c"), to = c("b", "c", NA))
  partial_coords <- list(x = c(a = 0, b = 1), y = c(a = 0, b = 1))

  expect_message(tidy_dag <- as_tidy_dagitty(edges, coords = partial_coords))

  node_coords <- pull_dag_data(tidy_dag) |>
    dplyr::distinct(name, x, y)

  expect_setequal(node_coords$name, c("a", "b", "c"))
  expect_false(anyNA(node_coords$x))
  expect_false(anyNA(node_coords$y))
  expect_equal(node_coords$x[node_coords$name == "a"], 0)
  expect_equal(node_coords$y[node_coords$name == "a"], 0)
  expect_equal(node_coords$x[node_coords$name == "b"], 1)
  expect_equal(node_coords$y[node_coords$name == "b"], 1)
})

test_that("tidy_dagitty() gives layout functions the isolated nodes", {
  withr::local_seed(1234)
  # deterministic layout: nodes laid out left to right in alphabetical order
  seq_layout <- function(.edges) {
    nodes <- sort(unique(c(.edges$name, .edges$to)))
    nodes <- nodes[!is.na(nodes)]
    tibble::tibble(name = nodes, x = seq_along(nodes), y = 0)
  }

  # `z` takes part in no edge
  dag <- dagitty::dagitty("dag { x -> y \n z }")

  expect_no_message(
    tidy_dag <- tidy_dagitty(
      dag,
      layout = seq_layout,
      use_existing_coords = FALSE
    )
  )

  node_coords <- pull_dag_data(tidy_dag) |>
    dplyr::distinct(name, x, y)

  expect_setequal(node_coords$name, c("x", "y", "z"))
  # every position comes from `seq_layout()`, isolated nodes included
  expect_equal(node_coords$x[node_coords$name == "x"], 1)
  expect_equal(node_coords$x[node_coords$name == "y"], 2)
  expect_equal(node_coords$x[node_coords$name == "z"], 3)
  expect_equal(node_coords$y, c(0, 0, 0))
})

test_that("as_tidy_dagitty() keeps the labels it is given", {
  labels <- c("c" = "confounder", "x" = "exposure", "y" = "outcome")
  from_df <- data.frame(name = c("c", "c", "x"), to = c("x", "y", "y")) |>
    as_tidy_dagitty(labels = labels, seed = 1234)

  expect_true(has_labels(pull_dag(from_df)))
  expect_equal(label(pull_dag(from_df)), labels)

  dag_data <- pull_dag_data(from_df)
  expect_true("label" %in% names(dag_data))
  expect_equal(unique(dag_data$label[dag_data$name == "c"]), "confounder")
  expect_equal(unique(dag_data$label[dag_data$name == "x"]), "exposure")

  from_list <- as_tidy_dagitty(
    list("x", "y"),
    labels = c("x" = "exposure", "y" = "outcome"),
    seed = 1234
  )
  expect_equal(
    label(pull_dag(from_list)),
    c("x" = "exposure", "y" = "outcome")
  )
  expect_true("label" %in% names(pull_dag_data(from_list)))
})

test_that("visual: as_tidy_dagitty() renders supplied labels", {
  withr::local_seed(1234)
  tidy_dag <- data.frame(name = c("c", "c", "x"), to = c("x", "y", "y")) |>
    as_tidy_dagitty(
      labels = c("c" = "confounder", "x" = "exposure", "y" = "outcome"),
      seed = 1234
    )
  # a regression here must fail, not skip
  expect_true("label" %in% names(pull_dag_data(tidy_dag)))
  expect_doppelganger(
    "as_tidy_dagitty renders supplied labels",
    ggdag(tidy_dag, use_labels = TRUE)
  )
})

test_that("as_tidy_dagitty() builds a node-only DAG from a single time point", {
  tidy_dag <- as_tidy_dagitty(list(c("a", "b", "c")), seed = 42)
  dag_data <- pull_dag_data(tidy_dag)

  expect_s3_class(tidy_dag, "tidy_dagitty")
  expect_setequal(unique(dag_data$name), c("a", "b", "c"))
  expect_setequal(names(pull_dag(tidy_dag)), c("a", "b", "c"))
  expect_true(all(is.na(dag_data$to)))
  expect_equal(n_edges(tidy_dag), 0)
  expect_false(anyNA(dag_data$x))
  expect_false(anyNA(dag_data$y))
})

test_that("as_tidy_dagitty() errors informatively on an empty list", {
  expect_error(as_tidy_dagitty(list()), class = "ggdag_type_error")
})

test_that("as_tidy_dagitty() empty list error message", {
  # a regression here must fail, not skip
  expect_s3_class(
    tryCatch(as_tidy_dagitty(list()), error = identity),
    "ggdag_type_error"
  )

  expect_ggdag_error(as_tidy_dagitty(list()))
})

test_that("as_tidy_dagitty() errors informatively on empty time points", {
  expect_error(
    as_tidy_dagitty(list(character(0))),
    class = "ggdag_type_error"
  )
  expect_error(
    as_tidy_dagitty(list("a", character(0))),
    class = "ggdag_type_error"
  )
})

test_that("as_tidy_dagitty() empty time point error message", {
  # a regression here must fail, not skip
  expect_s3_class(
    tryCatch(as_tidy_dagitty(list(character(0))), error = identity),
    "ggdag_type_error"
  )

  expect_ggdag_error(as_tidy_dagitty(list(character(0))))
  expect_ggdag_error(as_tidy_dagitty(list("a", character(0))))
})

test_that("as_tidy_dagitty() warns that a list ignores saturate = FALSE", {
  time_points <- list(c("x", "z"), "y")
  saturated <- as_tidy_dagitty(time_points)

  expect_warning(
    tidy_dag <- as_tidy_dagitty(time_points, saturate = FALSE),
    class = "ggdag_saturate_ignored_warning"
  )
  expect_equal(pull_dag(tidy_dag), pull_dag(saturated))
  expect_true(is_adjacent(tidy_dag, "x", "y"))
  expect_true(is_adjacent(tidy_dag, "z", "y"))

  expect_no_warning(as_tidy_dagitty(time_points, saturate = TRUE))

  expect_snapshot(
    tidy_dag <- as_tidy_dagitty(time_points, saturate = FALSE),
    cnd_class = TRUE
  )
})

test_that("as_tidy_dagitty() rejects unsupported direction values", {
  expect_error(
    as_tidy_dagitty(
      data.frame(name = "a", to = "b", direction = "<-"),
      seed = 1234
    ),
    class = "ggdag_dag_error"
  )
  expect_error(
    as_tidy_dagitty(
      data.frame(name = "a", to = "b", direction = "=>"),
      seed = 1234
    ),
    class = "ggdag_dag_error"
  )
})

test_that("as_tidy_dagitty() direction error message", {
  # a regression here must fail, not skip
  expect_s3_class(
    tryCatch(
      as_tidy_dagitty(
        data.frame(name = "a", to = "b", direction = "<-"),
        seed = 1234
      ),
      error = identity
    ),
    "ggdag_dag_error"
  )

  expect_ggdag_error(
    as_tidy_dagitty(
      data.frame(name = "a", to = "b", direction = "<-"),
      seed = 1234
    )
  )
})

test_that("as_tidy_dagitty() keeps supported direction values in sync", {
  purrr::walk(c("->", "<->", "--"), \(.direction) {
    tidy_dag <- as_tidy_dagitty(
      data.frame(name = "a", to = "b", direction = .direction),
      seed = 1234
    )
    dag_data <- pull_dag_data(tidy_dag)

    expect_equal(
      as.character(dag_data$direction[dag_data$name == "a"]),
      .direction
    )
    expect_equal(n_edges(tidy_dag), 1)
    expect_equal(n_edges(tidy_dag), nrow(dagitty::edges(pull_dag(tidy_dag))))
  })

  # node-only rows carry no direction and must stay acceptable
  node_only <- as_tidy_dagitty(
    data.frame(name = c("a", "b", "c"), to = c("b", NA, NA)),
    seed = 1234
  )
  expect_equal(n_edges(node_only), 1)
})

test_that("as_tidy_dagitty() passes the time-ordered layout's own arguments on", {
  # The size guard tells the reader to set `force_y = FALSE`, so every entry
  # point that lays a DAG out time-ordered takes it
  skip_if_slow()
  time_points <- list(c("a", "b"), c("c", "d", "e"), "f")
  evenly <- tidy_node_coords(as_tidy_dagitty(time_points, force_y = FALSE))
  expect_false(identical(
    evenly,
    tidy_node_coords(as_tidy_dagitty(time_points))
  ))
  expect_identical(
    evenly,
    tidy_node_coords(
      as_tidy_dagitty(
        time_points,
        layout = time_ordered_coords(force_y = FALSE)
      )
    )
  )

  edges <- data.frame(name = c("a", "a", "b"), to = c("b", "c", "c"))
  evenly <- tidy_node_coords(as_tidy_dagitty(edges, force_y = FALSE))
  expect_false(identical(evenly, tidy_node_coords(as_tidy_dagitty(edges))))
  expect_identical(
    evenly,
    tidy_node_coords(
      as_tidy_dagitty(edges, layout = time_ordered_coords(force_y = FALSE))
    )
  )
})

test_that("force_y = FALSE silences the size guard in as_tidy_dagitty()", {
  # 22 time points of 3, saturated, is too large to refine
  skip_if_slow()
  time_points <- lapply(1:22, function(i) paste0("t", i, "_", 1:3))
  expect_message(
    as_tidy_dagitty(time_points),
    "force_y = FALSE",
    class = "ggdag_layout_size_guard"
  )
  expect_no_message(
    as_tidy_dagitty(time_points, force_y = FALSE),
    class = "ggdag_layout_size_guard"
  )
})

# The seed argument ------------------------------------------------------------

# Every call that takes `seed`, each laying out the same DAG with the
# random `nicely` layout. The DAG carries no coordinates, so every layout is
# drawn from the generator. It is built before the call, because dagitty
# draws from the generator itself.
seeded_dag <- dagitty::dagitty(
  "dag{a -> b; b -> c; a -> c; d -> c; e -> a; e -> d}"
)
seeded_layout_calls <- list(
  tidy_dagitty = function(seed) {
    tidy_dagitty(seeded_dag, seed = seed, layout = "nicely")
  },
  as_tidy_dagitty.dagitty = function(seed) {
    as_tidy_dagitty(seeded_dag, seed = seed, layout = "nicely")
  },
  as_tidy_dagitty.data.frame = function(seed) {
    as_tidy_dagitty(
      data.frame(name = c("x", "z"), to = c("y", "y")),
      seed = seed,
      layout = "nicely"
    )
  },
  as_tidy_dagitty.list = function(seed) {
    as_tidy_dagitty(list(c("x", "z"), "y"), seed = seed, layout = "nicely")
  },
  dag_saturate = function(seed) {
    dag_saturate(seeded_dag, seed = seed, layout = "nicely")
  }
)

test_that("every seeded layout call draws its layout from the seed", {
  skip_if_slow()
  withr::local_preserve_seed()
  expect_true(all(is.na(dagitty::coordinates(seeded_dag)$x)))
  for (nm in names(seeded_layout_calls)) {
    expect_false(
      identical(
        pull_dag_data(seeded_layout_calls[[nm]](1234)),
        pull_dag_data(seeded_layout_calls[[nm]](4321))
      ),
      label = paste(nm, "gives the same layout for two seeds")
    )
  }
})

test_that("a seeded layout leaves the global random number generator as it was", {
  withr::local_preserve_seed()
  for (nm in names(seeded_layout_calls)) {
    set.seed(99)
    before <- get(".Random.seed", envir = globalenv())
    seeded_layout_calls[[nm]](1234)
    expect_identical(
      get(".Random.seed", envir = globalenv()),
      before,
      label = paste(nm, "leaves .Random.seed")
    )
  }
})

test_that("a seeded layout leaves an unseeded session unseeded", {
  withr::local_preserve_seed()
  for (nm in names(seeded_layout_calls)) {
    if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
      rm(".Random.seed", envir = globalenv())
    }
    seeded_layout_calls[[nm]](1234)
    expect_false(
      exists(".Random.seed", envir = globalenv(), inherits = FALSE),
      label = paste(nm, "creates .Random.seed")
    )
  }
})

test_that("a seeded layout is the layout drawn after setting that seed", {
  skip_if_slow()
  withr::local_preserve_seed()
  for (nm in names(seeded_layout_calls)) {
    seeded <- pull_dag_data(seeded_layout_calls[[nm]](1234))
    set.seed(1234)
    after_set_seed <- pull_dag_data(seeded_layout_calls[[nm]](NULL))
    expect_identical(seeded, after_set_seed, label = nm)
    expect_identical(
      pull_dag_data(seeded_layout_calls[[nm]](1234)),
      seeded,
      label = nm
    )
  }
})

# -- the layout ggdag computes stays out of the dagitty object ---------------

test_that("tidy_dagitty() leaves a computed layout out of a DAG without coordinates", {
  # framework's CRAN test of exporting a tidy DAG, which passes under ggdag
  # 0.2.13: ggdag's own layout is not sent as positions
  graph <- dagify(
    cancer ~ smoking + age + genotype,
    smoking ~ age + genotype,
    exposure = "smoking",
    outcome = "cancer",
    latent = "genotype",
    labels = c(smoking = "Smoking", genotype = "Genotype")
  )
  tidy <- tidy_dagitty(graph, seed = 1)
  dag_text <- paste(as.character(pull_dag(tidy)), collapse = "\n")
  expect_false(grepl("pos=", dag_text, fixed = TRUE))
  expect_match(dag_text, "genotype [latent]", fixed = TRUE)
  expect_identical(label(pull_dag(tidy)), label(graph))

  # so a layout named when the DAG is tidied again is the one drawn
  circle <- tidy_dagitty(pull_dag(tidy), layout = "circle")
  nodes <- unique(pull_dag_data(circle)[, c("name", "x", "y")])
  expect_equal(sqrt(nodes$x^2 + nodes$y^2), rep(1, nrow(nodes)))

  # and the pulled DAG takes no axis from a layout whose coordinates it does
  # not carry, so the routed edges of the new layout are laid out afresh
  dag <- dagify(y ~ x + z + m, x ~ z, m ~ x, w ~ z, y ~ w, q ~ x, y ~ q)
  down <- tidy_dagitty(dag, layout = "time_ordered", direction = "y")
  expect_identical(layout_direction(down), "y")
  expect_null(layout_direction(tidy_dagitty(pull_dag(down), layout = "grid")))
})

test_that("tidy_dagitty() keeps the coordinates a DAG came with in step with its data", {
  dag <- dagify(
    y ~ x,
    coords = list(x = c(x = 0, y = 1), y = c(x = 0, y = 0))
  )
  tidy <- tidy_dagitty(dag)
  expect_equal(
    dagitty::coordinates(pull_dag(tidy)),
    list(x = c(x = 0, y = 1), y = c(x = 0, y = 0))
  )
})

test_that("a string of dagitty syntax works wherever a DAG does", {
  dag_string <- "dag { x [exposure]; y [outcome]; x -> y; z -> x; z -> y }"
  dag <- dagitty::dagitty(dag_string)

  expect_equal(pull_dag(dag_string), dag)
  expect_equal(pull_dag_data(dag_string), pull_dag_data(dag))
  expect_equal(tidy_dagitty(dag_string), tidy_dagitty(dag))
  expect_equal(ggdag(dag_string)$data, ggdag(dag)$data)
  expect_equal(ggdag_paths(dag_string)$data, ggdag_paths(dag)$data)
  expect_equal(node_parents(dag_string, "y"), node_parents(dag, "y"))
  expect_equal(dag_adjustment_sets(dag_string), dag_adjustment_sets(dag))
  expect_equal(query_parents(dag_string), query_parents(dag))
  expect_equal(is_collider(dag_string, "y"), is_collider(dag, "y"))
  expect_equal(
    is_collider(dag_string, "y", downstream = FALSE),
    is_collider(dag, "y", downstream = FALSE)
  )
  expect_equal(
    is_downstream_collider(dag_string, "y"),
    is_downstream_collider(dag, "y")
  )
  expect_equal(
    curve_edge(dag_string, "x", "y", 0.3),
    curve_edge(dag, "x", "y", 0.3)
  )
  curved <- data.frame(from = "x", to = "y", curvature = 0.3)
  expect_equal(
    set_curve_edges(dag_string, curved),
    set_curve_edges(dag, curved)
  )
})

test_that("a DAG string taken from a character vector plots", {
  # one element of a vector of candidate DAGs, as a package might store them
  candidates <- c("dag { a -> b; b -> c }", "dag { c -> b; b -> a }")
  p <- ggdag(candidates[1]) + theme_dag()

  expect_s3_class(p, "ggplot")
  expect_no_error(ggplot2::ggplot_build(p))
  expect_setequal(p$data$name, c("a", "b", "c"))
})

test_that("a malformed DAG string raises dagitty's parse error", {
  err <- tryCatch(tidy_dagitty("dag { x -> y"), error = identity)

  expect_s3_class(err, "error")
  expect_false(inherits(err, "ggdag_type_error"))
  expect_match(conditionMessage(err), "SyntaxError")
})

test_that("character input that is not one string is still rejected", {
  for (x in list(
    c("dag { x -> y }", "dag { y -> x }"),
    character(),
    NA_character_
  )) {
    expect_error(
      tidy_dagitty(x),
      "string of dagitty syntax",
      class = "ggdag_type_error"
    )
    expect_error(
      ggdag(x),
      "string of dagitty syntax",
      class = "ggdag_type_error"
    )
    expect_error(
      query_parents(x),
      "string of dagitty syntax",
      class = "ggdag_type_error"
    )
    expect_error(
      is_collider(x, "y"),
      "string of dagitty syntax",
      class = "ggdag_type_error"
    )
    expect_error(
      curve_edge(x, "x", "y"),
      "string of dagitty syntax",
      class = "ggdag_type_error"
    )
  }
})
