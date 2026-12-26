# Return the first layer of `p` drawn by `geom_class`, or NULL if there is none.
find_layer <- function(p, geom_class) {
  is_match <- purrr::map_lgl(p$layers, \(layer) {
    inherits(layer$geom, geom_class)
  })

  if (!any(is_match)) {
    return(NULL)
  }

  p$layers[[which(is_match)[[1]]]]
}

test_that("dags canonicalize correctly", {
  withr::local_seed(1234)
  test_dag <- dagify(y ~ x + z, x ~ ~z)
  p <- ggdag_canonical(test_dag)
  expect_doppelganger("ggdag_canonical() expands ~~", p)
})

test_that("node_canonical() expands bidirected edges via latent variables", {
  dag <- dagify(y ~ x + z, x ~ ~z)
  canon <- node_canonical(dag)

  expect_s3_class(canon, "tidy_dagitty")

  canon_data <- pull_dag_data(canon)
  edges <- dplyr::filter(canon_data, !is.na(.data$to))
  expected_edges <- dagitty::edges(dagitty::canonicalize(dag)$g)

  expect_setequal(
    paste(edges$name, edges$to),
    paste(expected_edges$v, expected_edges$w)
  )
  expect_equal(dagitty::latents(pull_dag(canon)), "L1")
  expect_false(any(as.character(canon_data$direction) == "<->", na.rm = TRUE))
})

test_that("node_canonical() preserves exposures and outcomes", {
  dag <- dagify(y ~ x + z, x ~ ~z, exposure = "x", outcome = "y")
  canon <- node_canonical(dag)

  expect_equal(dagitty::exposures(pull_dag(canon)), "x")
  expect_equal(dagitty::outcomes(pull_dag(canon)), "y")
})

test_that("node_canonical() keeps the labels of the original DAG", {
  dag <- dagify(
    y ~ x + z,
    x ~ ~z,
    labels = c(y = "Outcome", x = "Exposure", z = "Confounder")
  )
  canon <- node_canonical(dag)

  expect_true(has_labels(canon))
  expect_equal(
    label(canon),
    c(y = "Outcome", x = "Exposure", z = "Confounder")
  )

  canon_data <- pull_dag_data(canon)
  expect_equal(
    canon_data$label[canon_data$name == "x"][[1]],
    "Exposure"
  )
  # the latent variable dagitty introduces has no label of its own
  expect_true(all(is.na(canon_data$label[canon_data$name == "L1"])))

  p <- ggdag_canonical(dag, use_labels = TRUE)
  expect_s3_class(p, "ggplot")
  expect_equal(
    rlang::as_label(find_layer(p, "GeomDagLabelAuto")$mapping$label),
    "label"
  )
  expect_doppelganger("ggdag_canonical() keeps labels", p)
})

test_that("ggdag_canonical() lays out only the canonical DAG", {
  # A DAG too large for the time-ordered layout to refine, so each layout of
  # it says so once: the input is not laid out before it is canonicalized
  skip_if_slow()
  nodes <- paste0("x", seq_len(300))
  joined <- withr::with_seed(
    1,
    upper.tri(diag(300)) & matrix(stats::runif(300 * 300) < 0.03, 300, 300)
  )
  pairs <- which(joined, arr.ind = TRUE)
  dag <- dagitty::dagitty(paste0(
    "dag { ",
    paste(nodes[pairs[, 1]], "->", nodes[pairs[, 2]], collapse = "; "),
    " }"
  ))

  seen <- new.env()
  seen$guarded <- 0L
  withCallingHandlers(
    ggdag_canonical(dag),
    ggdag_layout_size_guard = function(cnd) {
      seen$guarded <- seen$guarded + 1L
      invokeRestart("muffleMessage")
    }
  )
  expect_identical(seen$guarded, 1L)
})

test_that("ggdag_canonical() returns a ggplot", {
  dag <- dagify(y ~ x + z, x ~ ~z)
  expect_s3_class(ggdag_canonical(dag), "ggplot")
})

test_that("ggdag_canonical() defaults label_col to black", {
  dag <- dagify(y ~ x + z, x ~ ~z)

  expect_equal(
    formals(ggdag_canonical)$label_col,
    formals(ggdag_collider)$label_col
  )

  p <- ggdag_canonical(dag, use_labels = TRUE, label = name)
  label_layer <- find_layer(p, "GeomDagLabelAuto")
  expect_equal(label_layer$aes_params$colour, "black")

  expect_doppelganger("ggdag_canonical() draws black labels", p)
})

test_that("ggdag_canonical() accepts the standard quick plot arguments", {
  dag <- dagify(y ~ x + z, x ~ ~z)

  standard_args <- c(
    "size",
    "edge_width",
    "edge_cap",
    "arrow_length",
    "unified_legend",
    "key_glyph"
  )
  expect_true(all(standard_args %in% names(formals(ggdag_canonical))))

  p <- ggdag_canonical(dag, size = 2)
  node_layer <- find_layer(p, "GeomDagPoint")
  expect_equal(node_layer$aes_params$size, 32)
})

test_that("ggdag_canonical() forwards text, label, node, and stylized", {
  skip_if_slow()
  withr::local_options(lifecycle_verbosity = "quiet")
  dag <- dagify(y ~ x + z, x ~ ~z)

  p_text <- ggdag_canonical(dag, text = to)
  expect_equal(
    rlang::as_label(find_layer(p_text, "GeomDagText")$mapping$label),
    "to"
  )

  p_label <- ggdag_canonical(dag, use_labels = TRUE, label = to)
  expect_equal(
    rlang::as_label(find_layer(p_label, "GeomDagLabelAuto")$mapping$label),
    "to"
  )

  p_stylized <- ggdag_canonical(dag, stylized = TRUE)
  expect_false(is.null(find_layer(p_stylized, "GeomDagNode")))
  expect_null(find_layer(p_stylized, "GeomDagPoint"))

  p_node <- ggdag_canonical(dag, node = FALSE)
  expect_null(find_layer(p_node, "GeomDagPoint"))
})

test_that("ggdag_canonical() passes ... to the tidy_dagitty() that lays out the canonical DAG", {
  dag <- dagify(y ~ x + z, x ~ ~z)

  expected <- tidy_node_coords(node_canonical(dag, layout = "circle"))
  actual <- node_coords(ggdag_canonical(dag, layout = "circle"))

  expect_equal(actual$name, expected$name)
  expect_equal(actual$x, expected$x)
  expect_equal(actual$y, expected$y)
})

test_that("ggdag_canonical() carries the standard quick-plotter defaults", {
  # the sibling quick plotters fall back to `FALSE` when no label option is
  # set, and validate `edge_type` against the full set of choices
  expect_equal(
    formals(ggdag_canonical)$use_labels,
    formals(ggdag_status)$use_labels
  )
  expect_equal(
    formals(ggdag_canonical)$edge_type,
    formals(ggdag_status)$edge_type
  )
})

test_that("node_canonical() takes only DAGs, without laying the input out", {
  # dagitty canonicalizes a MAG and fails on the other graph types with an
  # error of its own; the check that tidying the input made has to stay
  skip_if_slow()
  local_mocked_bindings(
    tidy_dagitty = function(...) stop("the input was laid out")
  )
  graphs <- c(
    pdag = "pdag { x -- y ; y -> z }",
    pag = "pag { x @-> y ; y -> z }",
    graph = "graph { x -- y ; y -- z }",
    digraph = "digraph { x -> y ; y -> z }",
    mag = "mag { x -- y ; y -> z }"
  )
  for (graph_type in names(graphs)) {
    graph <- dagitty::dagitty(graphs[[graph_type]])
    expect_identical(dagitty::graphType(graph), graph_type)
    expect_error(
      node_canonical(graph),
      "graph type",
      class = "ggdag_dag_error"
    )
    expect_error(
      ggdag_canonical(graph),
      "graph type",
      class = "ggdag_dag_error"
    )
  }
})

test_that("node_canonical() names the argument a graph of the wrong type came in", {
  expect_ggdag_error(node_canonical(dagitty::dagitty("pdag { x -- y }")))
})
