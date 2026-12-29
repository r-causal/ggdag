test_that("fortify methods work correctly", {
  dag <- dagify(y ~ x + z, x ~ z)
  tidy_dag <- tidy_dagitty(dag)

  # Test fortify.tidy_dagitty
  fortified_tidy <- fortify(tidy_dag)
  expect_s3_class(fortified_tidy, "data.frame")
  expect_true(all(
    c("name", "x", "y", "to", "xend", "yend") %in% names(fortified_tidy)
  ))

  # Test fortify.dagitty
  fortified_dag <- fortify(dag)
  expect_s3_class(fortified_dag, "data.frame")
  expect_true(all(
    c("name", "x", "y", "to", "xend", "yend") %in% names(fortified_dag)
  ))
})

test_that("data frame conversion methods work", {
  dag <- dagify(y ~ x + z, x ~ z)
  tidy_dag <- tidy_dagitty(dag)

  # Test as.data.frame
  df <- as.data.frame(tidy_dag)
  expect_s3_class(df, "data.frame")
  expect_false(inherits(df, "tbl_df"))

  # Test with row.names - need to match actual number of rows
  n_rows <- nrow(pull_dag_data(tidy_dag))
  df_rownames <- as.data.frame(tidy_dag, row.names = 1:n_rows)
  expect_equal(rownames(df_rownames), as.character(1:n_rows))
})

test_that("tibble conversion methods work", {
  withr::local_options(list(lifecycle_verbosity = "quiet"))
  dag <- dagify(y ~ x + z, x ~ z)
  tidy_dag <- tidy_dagitty(dag)

  # Test as_tibble
  tbl <- as_tibble(tidy_dag)
  expect_s3_class(tbl, "tbl_df")
  expect_s3_class(tbl, "data.frame")
})

test_that("the as.tbl() method is registered for tidy_dagitty", {
  # ggdag 0.2.13 registered it, under a misspelled class name, as an S3
  # method rather than exporting it as a plain function
  methods_table <- get(".__S3MethodsTable__.", envir = asNamespace("dplyr"))
  expect_true(
    exists("as.tbl.tidy_dagitty", envir = methods_table, inherits = FALSE)
  )
  expect_false("as.tbl.tidy_dagitty" %in% getNamespaceExports("ggdag"))

  # dplyr 1.2.0 made `as.tbl()` defunct, so it no longer dispatches; with a
  # dplyr whose `as.tbl()` still does, it reaches the method
  if (utils::isS3stdGeneric(dplyr::as.tbl)) {
    withr::local_options(lifecycle_verbosity = "quiet")
    tidy_dag <- tidy_dagitty(dagify(y ~ x))
    tbl <- dplyr::as.tbl(tidy_dag)
    expect_s3_class(tbl, "tbl_df")
    expect_setequal(tbl$name, pull_dag_data(tidy_dag)$name)
  }
})

test_that("print method works correctly", {
  # Simple DAG
  skip_if_slow()
  dag1 <- dagify(y ~ x)
  tidy_dag1 <- tidy_dagitty(dag1)

  expect_output(print(tidy_dag1), "# A `dagitty` DAG with: 2 nodes and 1 edge")

  # DAG with exposure and outcome
  dag2 <- dagify(y ~ x + z, x ~ z, exposure = "x", outcome = "y")
  tidy_dag2 <- tidy_dagitty(dag2)

  output2 <- capture.output(print(tidy_dag2))
  expect_true(any(grepl("Exposure: x", output2)))
  expect_true(any(grepl("Outcome: y", output2)))

  # DAG with latent variables
  dag3 <- dagify(y ~ x + u, x ~ u, latent = "u")
  tidy_dag3 <- tidy_dagitty(dag3)

  output3 <- capture.output(print(tidy_dag3))
  expect_true(any(grepl("Latent: u", output3)))

  # DAG with collider paths
  dag4 <- dagify(m ~ x + y, y ~ x)
  tidy_dag4 <- tidy_dagitty(dag4)
  tidy_dag4 <- activate_collider_paths(tidy_dag4, adjust_for = "m")

  output4 <- capture.output(print(tidy_dag4))
  expect_true(any(grepl("Paths opened by conditioning", output4)))
})

test_that("tidy_dagitty print output snapshots", {
  # Skip on CI due to platform-dependent RNG differences in layout coordinates
  skip_on_ci()

  # Simple DAG
  dag1 <- dagify(y ~ x)
  tidy_dag1 <- tidy_dagitty(dag1, seed = 123, layout = "time_ordered")

  expect_snapshot(tidy_dag1)

  # DAG with exposure and outcome
  dag2 <- dagify(y ~ x + z, x ~ z, exposure = "x", outcome = "y")
  tidy_dag2 <- tidy_dagitty(dag2, seed = 123, layout = "time_ordered")

  expect_snapshot(tidy_dag2)

  # DAG with latent variables
  dag3 <- dagify(y ~ x + u, x ~ u, latent = "u")
  tidy_dag3 <- tidy_dagitty(dag3, seed = 123, layout = "time_ordered")

  expect_snapshot(tidy_dag3)

  # DAG with collider paths
  dag4 <- dagify(m ~ x + y, y ~ x)
  tidy_dag4 <- tidy_dagitty(dag4, seed = 123, layout = "time_ordered")
  tidy_dag4 <- activate_collider_paths(tidy_dag4, adjust_for = "m")

  expect_snapshot(tidy_dag4)

  # Complex DAG with all features
  complex_dag <- dagify(
    y ~ x + z + u,
    x ~ z + w,
    z ~ w,
    m ~ x + y,
    exposure = "x",
    outcome = "y",
    latent = "u",
    labels = c(x = "X", y = "Y", z = "Z", w = "W", m = "M", u = "U")
  )
  tidy_complex <- tidy_dagitty(complex_dag, seed = 123, layout = "time_ordered")

  expect_snapshot(tidy_complex)
})

test_that("new_tidy_dagitty constructor works", {
  dag <- dagify(y ~ x, labels = c(x = "Exposure", y = "Outcome"))
  dag_data <- dagify(y ~ x) |> tidy_dagitty() |> pull_dag_data()

  # Create new tidy_dagitty manually
  tidy_dag <- new_tidy_dagitty(dag_data, dag)
  expect_s3_class(tidy_dag, "tidy_dagitty")
  expect_equal(names(tidy_dag), c("data", "dag"))

  # Check that the dag component has labels
  expect_equal(label(pull_dag(tidy_dag)), c(x = "Exposure", y = "Outcome"))
})

test_that("tidy_dag_edges_and_coords handles missing direction column", {
  dag <- dagify(y ~ x + z, x ~ z)
  edges <- get_dagitty_edges(dag)

  # Remove direction column to test it gets added
  edges$direction <- NULL

  coords_df <- data.frame(
    name = c("x", "y", "z"),
    x = c(0, 2, 1),
    y = c(0, 0, 1)
  )

  result <- tidy_dag_edges_and_coords(edges, coords_df)
  expect_true("direction" %in% names(result))
  expect_s3_class(result$direction, "factor")
  expect_equal(levels(result$direction), c("->", "<->", "--"))
})

test_that("generate_layout with existing coordinates", {
  # Create edges data frame
  edges_df <- data.frame(
    name = c("x", "z", "z"),
    to = c("y", "x", "y")
  )

  # Provide existing coordinates
  coords <- list(
    x = c(x = 0, y = 2, z = 1),
    y = c(x = 0, y = 0, z = 1)
  )

  result <- generate_layout(edges_df, layout = "nicely", coords = coords)
  expect_equal(unname(result$x[result$name == "x"]), 0)
  expect_equal(unname(result$y[result$name == "x"]), 0)
  expect_equal(unname(result$x[result$name == "z"]), 1)
  expect_equal(unname(result$y[result$name == "z"]), 1)

  # Test with NA coordinates (should use layout algorithm)
  coords_na <- list(
    x = c(x = NA, y = NA, z = NA),
    y = c(x = NA, y = NA, z = NA)
  )

  result_na <- generate_layout(edges_df, layout = "nicely", coords = coords_na)
  expect_false(anyNA(result_na$x))
  expect_false(anyNA(result_na$y))
})

test_that("as_tidy_dagitty.data.frame with adjusted column", {
  # Create data frame with adjusted column
  dag_df <- data.frame(
    name = c("x", "z", "z", "y"),
    to = c("y", "x", "y", NA),
    adjusted = c("unadjusted", "adjusted", "adjusted", "unadjusted"),
    stringsAsFactors = FALSE
  )

  result <- as_tidy_dagitty(dag_df)
  dag <- pull_dag(result)

  # Check adjusted nodes
  adj_nodes <- dagitty::adjustedNodes(dag)
  expect_equal(adj_nodes, "z")

  # Test empty adjusted case
  dag_df2 <- data.frame(
    name = c("x", "z", "z"),
    to = c("y", "x", "y"),
    adjusted = rep("unadjusted", 3),
    stringsAsFactors = FALSE
  )

  result2 <- as_tidy_dagitty(dag_df2)
  dag2 <- pull_dag(result2)
  expect_length(dagitty::adjustedNodes(dag2), 0)
})

test_that("edge case: DAG with no edges", {
  # Create a DAG with only nodes, no edges
  dag_df <- data.frame(
    name = c("a", "b", "c"),
    to = c(NA, NA, NA),
    stringsAsFactors = FALSE
  )

  result <- as_tidy_dagitty(dag_df)
  expect_s3_class(result, "tidy_dagitty")
  expect_equal(n_edges(result), 0)
  # Isolated nodes are preserved in the data and the DAG
  expect_equal(n_nodes(result), 3)
  expect_setequal(names(pull_dag(result)), c("a", "b", "c"))
})

test_that("edge case: node-only DAG with a logical `to` column", {
  # `to = NA` recycles to a logical column, which the time-ordered layout used
  # to carry into the node-only rows it builds
  withr::local_options(ggdag.layout = "time_ordered")
  dag_df <- data.frame(name = c("a", "b", "c"), to = NA)
  expect_type(dag_df$to, "logical")

  result <- as_tidy_dagitty(dag_df)
  expect_s3_class(result, "tidy_dagitty")
  expect_equal(n_edges(result), 0)
  expect_equal(n_nodes(result), 3)
  expect_setequal(names(pull_dag(result)), c("a", "b", "c"))
  expect_type(pull_dag_data(result)$to, "character")
})

test_that("tidy_dagitty with use_existing_coords = FALSE", {
  dag <- dagify(
    y ~ x + z,
    x ~ z,
    coords = list(
      x = c(x = 0, y = 2, z = 1),
      y = c(x = 0, y = 0, z = 1)
    )
  )

  # Should ignore existing coords and generate new layout
  tidy_dag <- tidy_dagitty(dag, use_existing_coords = FALSE, seed = 123)
  coords_new <- pull_dag(tidy_dag) |> dagitty::coordinates()

  # Coordinates should be different from original
  # (with seed they should be consistent but different from manual coords)
  expect_true(coords_new$x["x"] != 0 || coords_new$y["x"] != 0)
})

test_that("dag_adjustment_sets print output snapshots", {
  # Skip on CI due to platform-dependent RNG differences in layout coordinates
  skip_on_ci()

  # Simple DAG with one adjustment set
  dag1 <- dagify(
    y ~ x + z,
    x ~ z,
    exposure = "x",
    outcome = "y"
  )
  adj_sets1 <- dag_adjustment_sets(dag1)

  expect_snapshot(adj_sets1)

  # Complex DAG with multiple adjustment sets
  dag2 <- dagify(
    y ~ x + z2 + w2 + w1,
    x ~ z1 + w1,
    z1 ~ w1 + v,
    z2 ~ w2 + v,
    w1 ~ ~w2,
    exposure = "x",
    outcome = "y"
  )
  adj_sets2 <- dag_adjustment_sets(dag2)

  expect_snapshot(adj_sets2)

  # DAG with no adjustment sets needed
  dag3 <- dagify(y ~ x, exposure = "x", outcome = "y")
  adj_sets3 <- dag_adjustment_sets(dag3)

  expect_snapshot(adj_sets3)
})

test_that("print says when no adjustment set closes the backdoor paths", {
  dag <- dagify(
    y ~ x + u,
    x ~ u,
    exposure = "x",
    outcome = "y",
    latent = "u"
  )
  expect_ggdag_warning(
    adj_sets <- dag_adjustment_sets(dag)
  )

  output <- capture.output(print(adj_sets))
  expect_true(any(grepl(
    "Adjustment sets: none (no set closes every backdoor path)",
    output,
    fixed = TRUE
  )))
})

test_that("print footer links the help topics when the console supports help links", {
  withr::local_options(
    cli.hyperlink = TRUE,
    cli.hyperlink_help = TRUE,
    cli.hyperlink_help_url_format = NULL
  )
  withr::local_envvar(R_CLI_HYPERLINK_HELP_URL_FORMAT = NA)
  footer <- pillar::tbl_format_footer(tidy_dagitty(dagify(y ~ x)), setup = NULL)
  expect_match(footer, "x-r-help:ggdag::pull_dag\a", fixed = TRUE)
  expect_match(footer, "x-r-help:ggdag::pull_dag_data\a", fixed = TRUE)
  expect_no_match(footer, "?ggdag::", fixed = TRUE)
})

test_that("dag_paths print output snapshots", {
  # Skip on CI due to platform-dependent RNG differences in layout coordinates
  skip_on_ci()

  # Simple DAG with paths
  dag1 <- dagify(
    y ~ x + z,
    x ~ z,
    exposure = "x",
    outcome = "y"
  )
  paths1 <- dag_paths(dag1, from = "x", to = "y", seed = 123)

  expect_snapshot(paths1)

  # Complex DAG with multiple paths
  dag2 <- dagify(
    y ~ x + z + w,
    x ~ z,
    z ~ w,
    exposure = "x",
    outcome = "y"
  )
  paths2 <- dag_paths(dag2, from = "x", to = "y", seed = 123)

  expect_snapshot(paths2)

  # DAG with only direct path
  dag3 <- dagify(y ~ x, exposure = "x", outcome = "y")
  paths3 <- dag_paths(dag3, from = "x", to = "y", seed = 123)

  expect_snapshot(paths3)
})

test_that("dag_paths() results print without exposure or outcome set", {
  dag <- dagify(y ~ x + z, x ~ z)
  paths <- dag_paths(dag, from = "x", to = "y")

  expect_no_error(capture.output(print(paths)))
})

test_that("dag_paths() print omits paths dagitty cannot describe", {
  dag <- dagify(
    y ~ x1 + x2,
    x1 ~ z,
    x2 ~ z,
    exposure = c("x1", "x2"),
    outcome = "y"
  )
  paths <- dag_paths(dag, from = "x1", to = "y")

  output <- capture.output(print(paths))
  paths_line <- grep("Paths:", output, value = TRUE)

  expect_length(paths_line, 1)
  expect_false(grepl("{}", paths_line, fixed = TRUE))

  # the count must match the paths actually listed
  claimed <- as.integer(sub(
    "^.*Paths: ([0-9]+) open path.*$",
    "\\1",
    paths_line
  ))
  listed <- regmatches(paths_line, gregexpr("\\{[^}]*\\}", paths_line))[[1]]
  expect_equal(claimed, length(listed))
})
