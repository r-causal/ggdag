test_that("repelled labels work", {
  withr::local_seed(1234)
  g <- dagify(
    m ~ x + y,
    y ~ x,
    exposure = "x",
    outcome = "y",
    latent = "m",
    labels = c("x" = "Exposure", "y" = "Outcome", "m" = "Collider")
  )

  p1 <- g |>
    tidy_dagitty() |>
    ggplot(aes(x = x, y = y, xend = xend, yend = yend)) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_text_repel(aes(label = name), show.legend = FALSE, seed = 1234)

  p2 <- g |>
    tidy_dagitty() |>
    dag_label(
      labels = c(
        "x" = "This is the exposure",
        "y" = "Here's the outcome",
        "m" = "Here is where they collide"
      )
    ) |>
    ggplot(aes(x = x, y = y, xend = xend, yend = yend)) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_text() +
    geom_dag_label_repel(
      aes(label = label, fill = label),
      col = "white",
      show.legend = FALSE,
      seed = 1234
    )

  p3 <- g |>
    tidy_dagitty() |>
    ggplot(aes(x = x, y = y, xend = xend, yend = yend)) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_label_repel2(
      aes(label = name),
      show.legend = FALSE,
      seed = 1234
    )

  p4 <- g |>
    tidy_dagitty() |>
    ggplot(aes(x = x, y = y, xend = xend, yend = yend)) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_text_repel2(
      aes(label = name),
      show.legend = FALSE,
      seed = 1234
    )

  expect_doppelganger("geom_dag_text_repel() repels names", p1)
  expect_doppelganger("geom_dag_label_repel() repels labels", p2)
  expect_doppelganger("geom_dag_label_repel2() repels labels", p3)
  expect_doppelganger("geom_dag_text_repel2() repels names", p4)
})

test_that("repel directional parameters work", {
  withr::local_seed(1234)
  g <- dagify(
    m ~ x + y,
    y ~ x,
    exposure = "x",
    outcome = "y"
  )

  # Test direction = "y"
  p_direction_y <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_text_repel(
      aes(label = name),
      direction = "y"
    )

  expect_doppelganger("repel direction y only", p_direction_y)

  # Test direction = "x"
  p_direction_x <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_text_repel(
      aes(label = name),
      direction = "x"
    )

  expect_doppelganger("repel direction x only", p_direction_x)
})

test_that("repel segment parameters work", {
  withr::local_seed(1234)
  g <- dagify(
    m ~ x + y,
    y ~ x,
    z ~ x + y,
    exposure = "x",
    outcome = "y"
  )

  # Test segment.linetype
  p_linetype <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_text_repel(
      aes(label = name),
      segment.linetype = 2
    )

  expect_doppelganger("repel segment linetype dashed", p_linetype)

  # Test segment.alpha
  p_alpha <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_text_repel(
      aes(label = name),
      segment.alpha = 0.3
    )

  expect_doppelganger("repel segment alpha 0.3", p_alpha)

  # Test segment.curvature
  p_curve <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_text_repel(
      aes(label = name),
      segment.curvature = -0.5
    )

  expect_doppelganger("repel segment curvature negative", p_curve)

  # Test combination of segment parameters
  p_combo <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_label_repel(
      aes(label = name),
      segment.linetype = 3,
      segment.alpha = 0.5,
      segment.curvature = 0.3,
      segment.size = 1.5
    )

  expect_doppelganger("repel segment parameters combined", p_combo)
})

test_that("repel min.segment.length works", {
  withr::local_seed(1234)
  g <- dagify(
    y ~ x,
    z ~ x,
    a ~ x
  )

  # With default min.segment.length
  p_default <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_text_repel(aes(label = name))

  expect_doppelganger("repel default min segment length", p_default)

  # With longer min.segment.length
  p_longer <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_text_repel(
      aes(label = name),
      min.segment.length = 2
    )

  expect_doppelganger("repel longer min segment length", p_longer)

  # With zero min.segment.length (all segments shown)
  p_zero <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_text_repel(
      aes(label = name),
      min.segment.length = 0
    )

  expect_doppelganger("repel zero min segment length", p_zero)
})

test_that("repel xlim and ylim constraints work", {
  withr::local_seed(1234)
  g <- dagify(
    y ~ x + z,
    z ~ a + b,
    x ~ a + b
  )

  # Constrain labels to center region
  p_constrained <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_text_repel(
      aes(label = name),
      xlim = c(-0.5, 0.5),
      ylim = c(-0.5, 0.5)
    )

  expect_doppelganger("repel constrained to center", p_constrained)
})

test_that("repel max.overlaps parameter works", {
  withr::local_seed(1234)
  # Create a dense DAG where labels will overlap
  g <- dagify(
    y ~ x1 + x2 + x3 + x4,
    x1 ~ z,
    x2 ~ z,
    x3 ~ z,
    x4 ~ z
  )

  # With default max.overlaps
  p_default_overlaps <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_text_repel(aes(label = name))

  expect_doppelganger("repel default max overlaps", p_default_overlaps)

  # With restricted max.overlaps
  p_restricted <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_text_repel(
      aes(label = name),
      max.overlaps = 2
    )

  expect_doppelganger("repel max overlaps 2", p_restricted)

  # With infinite max.overlaps (show all)
  p_infinite <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_text_repel(
      aes(label = name),
      max.overlaps = Inf
    )

  expect_doppelganger("repel infinite max overlaps", p_infinite)
})

test_that("repel seed parameter ensures reproducibility", {
  withr::local_seed(1234)
  g <- dagify(
    y ~ x + z,
    z ~ x
  )

  # Same seed should produce same layout
  p_seed1 <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_text_repel(
      aes(label = name),
      seed = 9999
    )

  p_seed2 <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_text_repel(
      aes(label = name),
      seed = 9999
    )

  # These should be identical
  expect_doppelganger("repel seed 9999 first", p_seed1)
  expect_doppelganger("repel seed 9999 second", p_seed2)

  # Different seed should produce different layout
  p_seed_different <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_text_repel(
      aes(label = name),
      seed = 1111
    )

  expect_doppelganger("repel seed 1111", p_seed_different)
})

test_that("repel point.size parameter works", {
  withr::local_seed(1234)
  g <- dagify(
    y ~ x,
    z ~ x
  )

  # Ignore data points completely
  p_no_points <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_text_repel(
      aes(label = name),
      point.size = NA
    )

  expect_doppelganger("repel ignoring data points", p_no_points)

  # Large point padding
  p_large_padding <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_text_repel(
      aes(label = name),
      point.padding = 3
    )

  expect_doppelganger("repel large point padding", p_large_padding)
})

test_that("repel node_size parameter sets point.size for node-aware repelling", {
  withr::local_seed(1234)
  g <- dagify(
    y ~ x,
    z ~ x
  )

  # node_size flows through geom_dag_text_repel
  p_text <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_edges() +
    geom_dag_point(size = 20) +
    geom_dag_text_repel(
      aes(label = name),
      node_size = 20
    )

  expect_doppelganger("repel text with node_size 20", p_text)
  expect_equal(repel_node_sizes(p_text), 20)

  # node_size flows through geom_dag_label_repel
  p_label <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_edges() +
    geom_dag_point(size = 20) +
    geom_dag_label_repel(
      aes(label = name),
      node_size = 20
    )

  expect_doppelganger("repel label with node_size 20", p_label)
  expect_equal(repel_node_sizes(p_label), 20)

  # the argument decides, not the node layer: a node_size auto-discovery would
  # never supply reaches the layer unchanged
  p_text_32 <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_edges() +
    geom_dag_point(size = 20) +
    geom_dag_text_repel(
      aes(label = name),
      node_size = 32
    )

  expect_equal(repel_node_sizes(p_text_32), 32)

  p_label_32 <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_edges() +
    geom_dag_point(size = 20) +
    geom_dag_label_repel(
      aes(label = name),
      node_size = 32
    )

  expect_equal(repel_node_sizes(p_label_32), 32)
})

test_that("geom_dag() threads node_size to repel labels", {
  skip_if_slow()
  g <- dagify(
    y ~ x + m,
    m ~ x,
    labels = c(
      "x" = "Exposure",
      "y" = "Outcome",
      "m" = "Mediator"
    )
  )

  # geom_dag() with use_labels should pass node_size to repel layer
  p <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag(
      use_labels = TRUE,
      label_geom = geom_dag_label_repel,
      node_size = 20,
      size = 1
    )

  expect_s3_class(p, "gg")
  expect_equal(repel_node_sizes(p), 20)

  # with no node layer drawn there is nothing for the repel layer to discover,
  # so a node size it carries can only have come from geom_dag()
  p_no_nodes <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag(
      use_labels = TRUE,
      label_geom = geom_dag_label_repel,
      use_nodes = FALSE,
      node_size = 30,
      size = 1
    )

  expect_equal(repel_node_sizes(p_no_nodes), 30)

  # Build the plot to verify no errors during rendering
  built <- ggplot2::ggplot_build(p)
  expect_s3_class(built, "ggplot_built")
})

test_that("repel geoms auto-discover node_size via ggplot_add", {
  g <- dagify(
    y ~ x + m,
    m ~ x
  )

  # geom_dag_node(size = 25) + geom_dag_text_repel() should auto-discover 25
  p <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_node(size = 25) +
    geom_dag_text_repel(aes(label = name))

  expect_s3_class(p, "gg")
  expect_equal(repel_node_sizes(p), 25)
  built <- ggplot2::ggplot_build(p)
  expect_s3_class(built, "ggplot_built")
})

test_that("repel geoms auto-discover node_size from geom_dag_point", {
  g <- dagify(
    y ~ x + m,
    m ~ x
  )

  p <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_point(size = 20) +
    geom_dag_label_repel(aes(label = name))

  expect_s3_class(p, "gg")
  expect_equal(repel_node_sizes(p), 20)
  built <- ggplot2::ggplot_build(p)
  expect_s3_class(built, "ggplot_built")
})

test_that("explicit node_size overrides auto-discovery in repel geoms", {
  g <- dagify(
    y ~ x + m,
    m ~ x
  )

  # Explicit node_size = 30 should override the discovered 25
  p <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_node(size = 25) +
    geom_dag_text_repel(aes(label = name), node_size = 30)

  expect_s3_class(p, "gg")
  expect_equal(repel_node_sizes(p), 30)
  built <- ggplot2::ggplot_build(p)
  expect_s3_class(built, "ggplot_built")
})

test_that("repel2 functions with custom defaults work visually", {
  withr::local_seed(1234)
  g <- dagify(
    y ~ x + m,
    m ~ x,
    exposure = "x",
    outcome = "y"
  )

  # Test text repel2 with overlapping labels
  p_text_repel2 <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_text_repel2(
      aes(label = name)
    )

  expect_doppelganger("text repel2 custom defaults", p_text_repel2)

  # Test label repel2 with overlapping labels
  p_label_repel2 <- g |>
    tidy_dagitty() |>
    adjust_for("m") |>
    ggplot(aes_dag()) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_label_repel2(
      aes(label = name, fill = adjusted)
    )

  expect_doppelganger("label repel2 custom defaults", p_label_repel2)
})

test_that("different edge types work", {
  withr::local_seed(1234)
  # w1 -> y and w1 <-> y run between the same pair of nodes. Only the fan
  # spreads a parallel pair apart; every other edge type draws one edge on top
  # of the other.
  dag <- dagify(
    y ~ x + z2 + w2 + w1,
    x ~ z1 + w1,
    z1 ~ w1 + v,
    z2 ~ w2 + v,
    L ~ w1 + w2,
    y ~ ~w1
  )
  nodes <- function(.data) {
    ggplot(.data, aes(x = x, y = y, xend = xend, yend = yend)) +
      geom_dag_point() +
      geom_dag_text()
  }
  p <- nodes(dag)

  expect_doppelganger(
    "geom_dag_edges_link() is straight",
    p + geom_dag_edges_link()
  )
  # geom_dag_edges_arc() bows every edge, adjacent layers included, where
  # the time-ordered layout clears its nodes only of the arcs it draws itself,
  # so this scene is placed by hand with every arc clear of every node
  arc_dag <- dagify(
    y ~ x + z2 + w2 + w1,
    x ~ z1 + w1,
    z1 ~ w1 + v,
    z2 ~ w2 + v,
    L ~ w1 + w2,
    y ~ ~w1,
    coords = list(
      x = c(v = 1, w1 = 1, w2 = 1, z1 = 2, L = 2, z2 = 3, x = 3, y = 4),
      y = c(v = 0, w1 = -0.5, w2 = 0.5, z1 = -0.5, L = 0, z2 = 0, x = -1, y = 0)
    )
  )
  expect_doppelganger(
    "geom_dag_edges_arc() is arcy",
    nodes(arc_dag) + geom_dag_edges_arc()
  )
  expect_doppelganger(
    "geom_dag_edges_diagonal() is arcy",
    p + geom_dag_edges_diagonal()
  )
  expect_doppelganger("geom_dag_edges_fan() is fany", p + geom_dag_edges_fan())
})
test_that("labels also work", {
  withr::local_seed(1234)
  g <- dagify(
    m ~ x + y,
    y ~ x,
    exposure = "x",
    outcome = "y",
    latent = "m",
    labels = c("x" = "Exposure", "y" = "Outcome", "m" = "Collider")
  )

  p1 <- g |>
    tidy_dagitty() |>
    ggplot(aes(x = x, y = y, xend = xend, yend = yend)) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_label(aes(label = label))

  expect_doppelganger("geom_dag_label() labels", p1)
})

test_that("circular layouts work correctly", {
  withr::local_seed(1234)
  # Test linear circular layout
  dag <- dagify(
    y ~ x + z,
    x ~ z,
    a ~ b,
    b ~ c,
    c ~ a
  )

  expect_warning(
    p_circular <- dag |>
      tidy_dagitty(layout = "linear", circular = TRUE) |>
      ggplot(aes(x = x, y = y, xend = xend, yend = yend)) +
      geom_dag_edges_arc() +
      geom_dag_point() +
      geom_dag_text(),
    class = "ggdag_cyclic_warning"
  )

  expect_doppelganger("circular layout with arc edges", p_circular)

  # Test that circular column is present in circular layouts
  expect_warning(
    tidy_dag_circular <- tidy_dagitty(dag, layout = "linear", circular = TRUE),
    class = "ggdag_cyclic_warning"
  )
  expect_true("circular" %in% names(pull_dag_data(tidy_dag_circular)))
  expect_true(all(pull_dag_data(tidy_dag_circular)$circular))
})

test_that("color aesthetic is mapped to edge_color for edge geoms", {
  skip_if_slow()
  dag <- dagify(y ~ x + z, x ~ z)
  tidy_dag <- tidy_dagitty(dag)

  # Test color mapping for geom_dag_edges_link
  p1 <- ggplot(tidy_dag, aes(x = x, y = y, xend = xend, yend = yend)) +
    geom_dag_edges_link(aes(color = name))

  # Build the plot to check the actual data
  built_p1 <- ggplot2::ggplot_build(p1)
  edge_data <- built_p1$data[[1]]

  # Verify that edge_colour is set from the name variable
  expect_true("edge_colour" %in% names(edge_data))
  # Should have different colors for different edges
  expect_true(length(unique(edge_data$edge_colour)) > 1)

  # Test colour mapping (British spelling)
  p2 <- ggplot(tidy_dag, aes(x = x, y = y, xend = xend, yend = yend)) +
    geom_dag_edges_arc(aes(colour = name))

  built_p2 <- ggplot2::ggplot_build(p2)
  edge_data2 <- built_p2$data[[1]]
  expect_true("edge_colour" %in% names(edge_data2))
  expect_true(length(unique(edge_data2$edge_colour)) > 1)

  # Test that existing edge_color mapping is preserved
  p3 <- ggplot(tidy_dag, aes(x = x, y = y, xend = xend, yend = yend)) +
    geom_dag_edges_diagonal(aes(color = name, edge_color = to))

  layer_mapping3 <- p3$layers[[1]]$mapping
  # Note: aes() converts color to colour internally
  expect_equal(rlang::as_label(layer_mapping3$edge_colour), "to")

  # Build to verify the edge_color is actually from 'to' not 'name'
  built_p3 <- ggplot2::ggplot_build(p3)
  edge_data3 <- built_p3$data[[1]]

  # The edge colors should be based on 'to' values, not 'name' values
  # We can check this by verifying the number of unique colors matches 'to' categories
  expect_true("edge_colour" %in% names(edge_data3))

  # Test that mapping is NOT applied when not explicitly provided to edge geom
  p4 <- ggplot(
    tidy_dag,
    aes(x = x, y = y, xend = xend, yend = yend, color = name)
  ) +
    geom_dag_edges_link()

  # The edge geom should not have edge_color mapping since color was in plot aes
  layer_mapping4 <- p4$layers[[1]]$mapping
  expect_false("edge_color" %in% names(layer_mapping4))
  expect_false("color" %in% names(layer_mapping4))
})

test_that("position_nudge_repel works with geom_dag_text_repel", {
  withr::local_seed(1234)
  test_dag <- dagify(
    y ~ x + z,
    z ~ x
  )

  # Test position_nudge_repel
  p_position <- test_dag |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_text_repel(
      aes(label = name),
      position = ggrepel::position_nudge_repel(x = 0.2, y = 0.2),
      min.segment.length = 0
    )

  expect_doppelganger("repel-position-nudge", p_position)
})

test_that("nudge_x and nudge_y parameters work with geom_dag_text_repel", {
  withr::local_seed(1234)
  test_dag <- dagify(
    y ~ x + z,
    z ~ x
  )

  # Test nudge_x and nudge_y
  p_nudge <- test_dag |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_text_repel(
      aes(label = name),
      nudge_x = 0.2,
      nudge_y = 0.2,
      min.segment.length = 0
    )

  expect_doppelganger("repel-nudge-params", p_nudge)
})

test_that("position_nudge_repel works with geom_dag_label_repel", {
  withr::local_seed(1234)
  test_dag <- dagify(
    y ~ x + z,
    z ~ x
  )

  # Test position_nudge_repel with labels
  p_label_position <- test_dag |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_label_repel(
      aes(label = name),
      position = ggrepel::position_nudge_repel(x = 0.15, y = 0.15),
      min.segment.length = 0
    )

  expect_doppelganger("repel-label-position-nudge", p_label_position)
})

test_that("nudge_x and nudge_y work with geom_dag_label_repel", {
  withr::local_seed(1234)
  test_dag <- dagify(
    y ~ x + z,
    z ~ x
  )

  # Test nudge params with labels
  p_label_nudge <- test_dag |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_label_repel(
      aes(label = name),
      nudge_x = 0.15,
      nudge_y = 0.15,
      min.segment.length = 0
    )

  expect_doppelganger("repel-label-nudge-params", p_label_nudge)
})

test_that("nudge parameters work with vectors", {
  withr::local_seed(1234)

  # Create dag with known node order
  dag_ordered <- dagify(
    d ~ a + b + c,
    c ~ a + b,
    b ~ a,
    coords = list(
      x = c(a = 0, b = 1, c = 2, d = 3),
      y = c(a = 0, b = 0, c = 0, d = 0)
    )
  )

  # Test vector nudges
  p_vector <- dag_ordered |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_text_repel(
      aes(label = name),
      nudge_x = c(0, 0.1, 0.2, 0.3),
      nudge_y = c(0.3, 0.2, 0.1, 0),
      min.segment.length = 0
    )

  expect_doppelganger("repel-vector-nudges", p_vector)
})

test_that("node_size_to_cap converts node size in pt to edge cap radius in mm", {
  # the cap stops the edge 2 mm beyond the node's radius of 0.375 mm per unit
  # of size, so the default node_size of 16 gives the 8 mm cap it always had
  expect_equal(node_size_to_cap(16), 8)
  # Larger nodes need larger caps
  expect_equal(node_size_to_cap(32), 14)
  # a node of no size leaves the gap alone
  expect_equal(node_size_to_cap(0), 2)
})

test_that("edge layers auto-discover node_size and sync edge caps", {
  g <- dagify(y ~ x, z ~ x)

  # When the node layer has size = 24, each edge stops 2 mm beyond the 9 mm
  # radius of the node drawn at its end
  p <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_point(size = 24) +
    geom_dag_edges_link()

  expect_equal(edge_cap_radii(p), 11)
})

test_that("edge layer auto-sync uses default when no node layer present", {
  g <- dagify(y ~ x, z ~ x)

  # No node layer → edge caps should stay at default 8mm
  p <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_edges_link()

  edge_layer <- NULL
  for (layer in p$layers) {
    if (
      inherits(layer$geom, "GeomDAGEdgePath") ||
        inherits(layer$geom, "GeomEdgePath")
    ) {
      edge_layer <- layer
      break
    }
  }

  # With no node layer, the edge layer should keep default caps (8mm from
  # GeomDAGEdgePath default_aes)
  expect_false(is.null(edge_layer))
  # No start_cap in mapping means it uses default_aes
  cap_quo <- edge_layer$mapping$start_cap
  expect_true(is.null(cap_quo))
})

test_that("explicit cap mapping overrides auto-sync", {
  g <- dagify(y ~ x, z ~ x)

  # Explicit cap should NOT be overridden by auto-discovery
  p <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_point(size = 24) +
    geom_dag_edges_link(
      aes(
        start_cap = ggraph::circle(5, "mm"),
        end_cap = ggraph::circle(5, "mm")
      )
    )

  edge_layer <- NULL
  for (layer in p$layers) {
    if (
      inherits(layer$geom, "GeomDAGEdgePath") ||
        inherits(layer$geom, "GeomEdgePath")
    ) {
      edge_layer <- layer
      break
    }
  }

  cap <- rlang::eval_tidy(edge_layer$mapping$start_cap)
  # Should be 5mm (explicitly set), not 12mm (auto-synced from node_size=24)
  expect_equal(unclass(cap)$width / 2, 5)
})

test_that("geom_dag_edges auto-syncs caps for both link and arc layers", {
  g <- dagify(
    y ~ x,
    x ~ ~z
  )

  p <- g |>
    tidy_dagitty() |>
    ggplot(aes_dag()) +
    geom_dag_point(size = 24) +
    geom_dag_edges()

  # geom_dag_edges returns a list of layers (link + arc)
  # Both should have auto-synced caps
  edge_layers <- Filter(
    \(layer) {
      inherits(layer$geom, "GeomDAGEdgePath") ||
        inherits(layer$geom, "GeomEdgePath")
    },
    p$layers
  )

  expect_length(edge_layers, 2)
  expect_equal(edge_cap_radii(p), 11)
})

test_that("geom_dag() label_geom parameter produces correct visuals", {
  withr::local_seed(1234)
  dag_labeled <- dagify(
    y ~ x + z,
    z ~ x,
    labels = c(x = "Exposure", y = "Outcome", z = "Mediator")
  )

  # Default: repelling labels
  p_default <- ggplot(dag_labeled, aes_dag()) +
    geom_dag(use_labels = TRUE) +
    theme_dag()

  # Static labels
  p_static <- ggplot(dag_labeled, aes_dag()) +
    geom_dag(use_labels = TRUE, label_geom = geom_dag_label) +
    theme_dag()

  # Repelling text
  p_text_repel <- ggplot(dag_labeled, aes_dag()) +
    geom_dag(use_labels = TRUE, label_geom = geom_dag_text_repel) +
    theme_dag()

  # Alternative repelling labels
  p_label_repel2 <- ggplot(dag_labeled, aes_dag()) +
    geom_dag(use_labels = TRUE, label_geom = geom_dag_label_repel2) +
    theme_dag()

  # Alternative repelling text
  p_text_repel2 <- ggplot(dag_labeled, aes_dag()) +
    geom_dag(use_labels = TRUE, label_geom = geom_dag_text_repel2) +
    theme_dag()

  expect_doppelganger("geom_dag-default-label_geom", p_default)
  expect_doppelganger("geom_dag-static-labels", p_static)
  expect_doppelganger("geom_dag-text-repel", p_text_repel)
  expect_doppelganger("geom_dag-label-repel2", p_label_repel2)
  expect_doppelganger("geom_dag-text-repel2", p_text_repel2)
})

test_that("edge_cap auto-sync adjusts caps based on node_size", {
  withr::local_seed(1234)
  dag <- dagify(y ~ x + z, x ~ z)

  # Default node_size (16) → auto cap = 8mm
  p_default <- dag |>
    tidy_dagitty() |>
    ggplot(aes(x = x, y = y, xend = xend, yend = yend)) +
    geom_dag_point() +
    geom_dag_edges_link() +
    geom_dag_text()

  expect_doppelganger("auto-sync-default-node-size", p_default)

  # Large node_size (32) → auto cap = 14mm (edges stop further from center)
  p_large <- dag |>
    tidy_dagitty() |>
    ggplot(aes(x = x, y = y, xend = xend, yend = yend)) +
    geom_dag_point(size = 32) +
    geom_dag_edges_link() +
    geom_dag_text()

  expect_doppelganger("auto-sync-large-node-size", p_large)

  # Small node_size (8) → auto cap = 5mm (edges closer to center)
  p_small <- dag |>
    tidy_dagitty() |>
    ggplot(aes(x = x, y = y, xend = xend, yend = yend)) +
    geom_dag_point(size = 8) +
    geom_dag_edges_link() +
    geom_dag_text()

  expect_doppelganger("auto-sync-small-node-size", p_small)
})

test_that("edge_cap auto-sync works with all edge types", {
  withr::local_seed(1234)
  # z -> x and z <-> x are parallel, so the fan has a pair to spread
  dag <- dagify(y ~ x + z, x ~ z, x ~ ~z)

  p_base <- dag |>
    tidy_dagitty() |>
    ggplot(aes(x = x, y = y, xend = xend, yend = yend)) +
    geom_dag_point(size = 24)

  expect_doppelganger(
    "auto-sync-arc-edges",
    p_base + geom_dag_edges_arc() + geom_dag_text()
  )

  expect_doppelganger(
    "auto-sync-diagonal-edges",
    p_base + geom_dag_edges_diagonal() + geom_dag_text()
  )

  expect_doppelganger(
    "auto-sync-fan-edges",
    p_base + geom_dag_edges_fan() + geom_dag_text()
  )

  expect_doppelganger(
    "auto-sync-link-arc-edges",
    p_base + geom_dag_edges() + geom_dag_text()
  )
})

test_that("explicit edge_cap overrides auto-sync", {
  withr::local_seed(1234)
  dag <- dagify(y ~ x + z, x ~ z)

  # User sets explicit cap via mapping — should NOT be overridden
  p_explicit <- dag |>
    tidy_dagitty() |>
    ggplot(aes(x = x, y = y, xend = xend, yend = yend)) +
    geom_dag_point(size = 32) +
    geom_dag_edges_link(
      aes(
        start_cap = ggraph::circle(5, "mm"),
        end_cap = ggraph::circle(5, "mm")
      )
    ) +
    geom_dag_text()

  expect_doppelganger("explicit-cap-overrides-auto-sync", p_explicit)
})

test_that("edges without node layer render without auto-sync", {
  withr::local_seed(1234)
  dag <- dagify(y ~ x + z, x ~ z)

  # No node layer → no auto-sync, edges use ggraph default behavior
  p_no_nodes <- dag |>
    tidy_dagitty() |>
    ggplot(aes(x = x, y = y, xend = xend, yend = yend)) +
    geom_dag_edges_link() +
    geom_dag_text()

  expect_doppelganger("edges-without-node-layer", p_no_nodes)
})

test_that("geom_dag_node (stylized) also triggers auto-sync", {
  withr::local_seed(1234)
  dag <- dagify(y ~ x + z, x ~ z)

  p_stylized <- dag |>
    tidy_dagitty() |>
    ggplot(aes(x = x, y = y, xend = xend, yend = yend)) +
    geom_dag_node(size = 24) +
    geom_dag_edges_link() +
    geom_dag_text()

  expect_doppelganger("auto-sync-with-stylized-node", p_stylized)
})

test_that("geom_dag_edges_fan() spreads only the parallel edges", {
  withr::local_seed(1234)
  # a -> z and a <-> z share a node pair and fan apart; b -> w shares its pair
  # with nothing and stays on the straight chord
  dag <- dagify(
    z ~ a,
    z ~ ~a,
    w ~ b,
    coords = list(
      x = c(a = 0, b = 0, z = 1, w = 1),
      y = c(a = 0, b = 1, z = 0, w = 1)
    )
  )

  p <- ggplot(dag, aes_dag()) +
    geom_dag_point() +
    geom_dag_edges_fan() +
    geom_dag_text()

  expect_doppelganger("geom_dag_edges_fan() with one parallel pair", p)
})

test_that("repel geoms honour the British spelling of segment.colour", {
  segment_colour <- function(layer) {
    if (inherits(layer, "dag_layer")) {
      layer <- layer$layer
    }
    layer$aes_params$segment.colour
  }

  expect_equal(
    segment_colour(geom_dag_label_repel(
      aes(label = label),
      segment.colour = "red"
    )),
    "red"
  )
  expect_equal(
    segment_colour(geom_dag_text_repel(
      aes(label = name),
      segment.colour = "red"
    )),
    "red"
  )
  expect_equal(
    segment_colour(geom_dag_label_repel2(
      aes(label = label),
      segment.colour = "red"
    )),
    "red"
  )

  # the American spelling still works, and wins when both are supplied
  expect_equal(
    segment_colour(geom_dag_label_repel(
      aes(label = label),
      segment.color = "blue"
    )),
    "blue"
  )
  expect_equal(
    segment_colour(geom_dag_label_repel(
      aes(label = label),
      segment.color = "blue",
      segment.colour = "red"
    )),
    "blue"
  )

  # the documented defaults are unchanged when neither spelling is given
  expect_equal(
    segment_colour(geom_dag_label_repel(aes(label = label))),
    "grey50"
  )
  expect_equal(
    segment_colour(geom_dag_text_repel(aes(label = name))),
    "#666666"
  )
})

test_that("geom_dag_text() and geom_dag_label() use a supplied stat", {
  tidy_dag <- tidy_dagitty(dagify(y ~ x))
  layer_stat <- function(layer) {
    p <- ggplot(tidy_dag, aes_dag()) + layer
    p$layers[[1]]$stat
  }

  # the default maps to StatNodes, as it always has
  expect_s3_class(layer_stat(geom_dag_text()), "StatNodes")
  expect_s3_class(layer_stat(geom_dag_text(stat = "identity")), "StatNodes")
  expect_s3_class(layer_stat(geom_dag_label()), "StatNodes")
  expect_s3_class(layer_stat(geom_dag_label(stat = "identity")), "StatNodes")

  # a supplied stat is used, as a string or as a ggproto object
  expect_s3_class(layer_stat(geom_dag_text(stat = "unique")), "StatUnique")
  expect_s3_class(
    layer_stat(geom_dag_text(stat = ggplot2::StatUnique)),
    "StatUnique"
  )
  expect_s3_class(layer_stat(geom_dag_label(stat = "unique")), "StatUnique")
  expect_s3_class(
    layer_stat(geom_dag_label(stat = ggplot2::StatUnique)),
    "StatUnique"
  )
})

test_that("geom_dag_label() does not silently swallow check_overlap", {
  # GeomLabel does not support check_overlap, so a user who supplies it
  # should hear about it rather than have it quietly dropped
  expect_warning(geom_dag_label(check_overlap = TRUE), "check_overlap")

  # geom_dag_text() supports it and passes it on
  expect_true(geom_dag_text(check_overlap = TRUE)$geom_params$check_overlap)
})

test_that("geom_dag_text()/geom_dag_label() honour an inherited label", {
  tidy_dag <- tidy_dagitty(dagify(
    y ~ x,
    labels = c(x = "Exposure", y = "Outcome")
  ))

  labels_drawn <- function(layer) {
    p <- ggplot(tidy_dag, aes_dag(label = label)) + layer
    unique(ggplot2::layer_data(p, 1)$label)
  }

  expect_setequal(labels_drawn(geom_dag_text()), c("Exposure", "Outcome"))
  expect_setequal(labels_drawn(geom_dag_label()), c("Exposure", "Outcome"))

  # a layer-level mapping still wins over the plot-level one
  expect_setequal(labels_drawn(geom_dag_text(aes(label = name))), c("x", "y"))

  # and node names remain the default when nothing maps label
  p_default <- ggplot(tidy_dag, aes_dag()) + geom_dag_text()
  expect_setequal(unique(ggplot2::layer_data(p_default, 1)$label), c("x", "y"))
})

test_that("one stored text layer serves plots with different mappings", {
  tidy_dag <- tidy_dagitty(dagify(
    y ~ x,
    labels = c(x = "Exposure", y = "Outcome")
  ))

  text_layer <- geom_dag_text()

  # the first plot maps no label, so the layer falls back to node names there
  p_names <- ggplot(tidy_dag, aes_dag()) + text_layer
  expect_setequal(unique(ggplot2::layer_data(p_names, 1)$label), c("x", "y"))

  # adding the same object to a plot that does map label must not replay the
  # fallback the first plot needed
  p_labels <- ggplot(tidy_dag, aes_dag(label = label)) + text_layer
  expect_setequal(
    unique(ggplot2::layer_data(p_labels, 1)$label),
    c("Exposure", "Outcome")
  )

  # and the stored layer itself is unchanged
  expect_null(text_layer$layer$mapping$label)
})

test_that("inherited label mappings look right", {
  withr::local_seed(1234)
  tidy_dag <- tidy_dagitty(dagify(
    y ~ x,
    labels = c(x = "Exposure", y = "Outcome")
  ))

  p <- ggplot(tidy_dag, aes_dag(label = label)) +
    geom_dag_point() +
    geom_dag_edges() +
    geom_dag_label()

  expect_doppelganger("geom_dag_label() with inherited label mapping", p)
})

# Number of edges actually drawn across a plot's DAG edge layers. ggraph edge
# geoms interpolate each edge into many rows sharing a group; ggarrow edge
# geoms keep one row per edge.
count_drawn_dag_edges <- function(plot) {
  built <- ggplot2::ggplot_build(plot)
  total <- 0
  for (i in seq_along(plot$layers)) {
    geom_class <- class(plot$layers[[i]]$geom)[1]
    if (!grepl("^GeomDAGEdge|^GeomDAGArrow", geom_class)) {
      next
    }
    layer_rows <- built$data[[i]]
    if (nrow(layer_rows) == 0) {
      next
    }
    total <- total +
      if (grepl("Arrow", geom_class)) {
        nrow(layer_rows)
      } else {
        length(unique(layer_rows$group))
      }
  }
  total
}

test_that("geom_dag(data = ) filters edges for every edge type and engine", {
  skip_if_slow()
  dag <- dagify(y ~ x + z, x ~ z)
  keep_zx <- function(.data) {
    dplyr::filter(.data, .data$name == "z" & .data$to == "x")
  }

  filtered <- function(...) {
    count_drawn_dag_edges(
      ggplot(dag, aes_dag()) + geom_dag(data = keep_zx, use_text = FALSE, ...)
    )
  }
  unfiltered <- function(...) {
    count_drawn_dag_edges(
      ggplot(dag, aes_dag()) + geom_dag(use_text = FALSE, ...)
    )
  }

  # the whole DAG has three directed edges
  expect_equal(unfiltered(), 3)
  expect_equal(unfiltered(edge_type = "link"), 3)
  expect_equal(unfiltered(edge_engine = "ggarrow"), 3)
  expect_equal(unfiltered(edge_engine = "ggarrow", edge_type = "link"), 3)

  # supplying data keeps only the z -> x edge, whatever draws it
  expect_equal(filtered(edge_type = "link"), 1)
  expect_equal(filtered(), 1)
  expect_equal(filtered(edge_engine = "ggarrow"), 1)
  expect_equal(filtered(edge_engine = "ggarrow", edge_type = "link"), 1)
})

test_that("geom_dag(data = ) accepts a data frame as well as a function", {
  skip_if_slow()
  dag <- dagify(y ~ x + z, x ~ z)
  edge_data <- dplyr::filter(
    pull_dag_data(tidy_dagitty(dag)),
    .data$name == "z" & !is.na(.data$to) & .data$to == "x"
  )

  p <- ggplot(dag, aes_dag()) + geom_dag(data = edge_data, use_text = FALSE)
  expect_equal(count_drawn_dag_edges(p), 1)
})

test_that("geom_dag(data = ) looks right with the default edge type", {
  withr::local_seed(1234)
  dag <- dagify(
    y ~ x + z,
    x ~ z,
    coords = list(x = c(x = 1, y = 2, z = 0), y = c(x = 0, y = 0, z = 1))
  )
  keep_zx <- function(.data) {
    dplyr::filter(.data, .data$name == "z" & .data$to == "x")
  }

  p <- ggplot(dag, aes_dag()) + geom_dag(data = keep_zx)
  expect_doppelganger("geom_dag() with filtered edge data", p)
})

test_that("repel geoms accept a Stat ggproto object", {
  tidy_dag <- tidy_dagitty(dagify(y ~ x))
  layer_stat <- function(layer) {
    if (is.null(layer)) {
      return(NULL)
    }
    p <- ggplot(tidy_dag, aes_dag()) + layer
    p$layers[[1]]$stat
  }

  identity_layer <- function(repel_geom) {
    tryCatch(
      repel_geom(aes(label = name), stat = ggplot2::StatIdentity),
      error = function(e) NULL
    )
  }

  expect_no_error(
    geom_dag_text_repel(aes(label = name), stat = ggplot2::StatIdentity)
  )
  expect_no_error(
    geom_dag_label_repel(aes(label = name), stat = ggplot2::StatIdentity)
  )

  text_layer <- identity_layer(geom_dag_text_repel)
  label_layer <- identity_layer(geom_dag_label_repel)
  expect_s3_class(layer_stat(text_layer), "StatIdentity")
  expect_s3_class(layer_stat(label_layer), "StatIdentity")

  # the default still selects the DAG-aware stat
  expect_s3_class(
    layer_stat(geom_dag_text_repel(aes(label = name))),
    "StatNodesRepel"
  )
  expect_s3_class(
    layer_stat(geom_dag_label_repel(aes(label = name))),
    "StatNodesRepel"
  )
})

test_that("repelled labels avoid drawn bidirected arcs", {
  withr::local_seed(1234)
  g <- dagify(
    y ~ x,
    m ~ ~x,
    coords = list(x = c(x = 0, y = 2, m = 1), y = c(x = 0, y = 0, m = 1.5))
  )

  p <- ggplot(tidy_dagitty(g), aes_dag()) +
    geom_dag_edges() +
    geom_dag_point() +
    geom_dag_label_repel(aes(label = name), seed = 1234)

  expect_doppelganger("repel labels around a bidirected arc", p)
})

# -- per-edge curvature and the ggraph engine ---------------------------------

curved_chain_dag <- function() {
  dagify(
    y ~ x + curved(m, 0.5),
    m ~ x,
    coords = list(x = c(x = 1, m = 2, y = 3), y = c(x = 0, m = 0, y = 0))
  )
}

test_that("per-edge curvature under the ggraph engine is signalled, not dropped", {
  withr::local_options(ggdag.edge_engine = "ggraph")

  # the ggraph edge layers cannot draw a per-edge curve, so a request for one
  # has to be reported rather than silently discarded
  expect_warning(
    ggdag(curved_chain_dag()),
    class = "ggdag_edge_curvature_warning"
  )
})

test_that("a DAG with no curved edge draws quietly under the ggraph engine", {
  withr::local_options(ggdag.edge_engine = "ggraph")

  dag <- dagify(
    y ~ x + m,
    m ~ x,
    coords = list(x = c(x = 1, m = 2, y = 3), y = c(x = 0, m = 0, y = 0))
  )

  expect_no_warning(ggdag(dag))
  # a curvature column that is all zeros is not a request for a curve either
  expect_no_warning(ggdag(curve_edge(tidy_dagitty(dag), "x", "m", 0)))
})

test_that("the ggarrow engine draws per-edge curvature without complaint", {
  withr::local_options(ggdag.edge_engine = "ggarrow")

  expect_no_warning(ggdag(curved_chain_dag()))
})

# The quick plotters below build their own edge layers so that they can colour
# or fade edges by an analysis column, and pass `use_edges = FALSE` on to
# `geom_dag()`. They have to report an ignored curvature themselves.

curved_analysis_dag <- function() {
  dag <- dagify(
    x ~ z,
    y ~ x + z,
    exposure = "x",
    outcome = "y",
    coords = list(x = c(x = 0, y = 2, z = 1), y = c(x = 0, y = 0, z = 1))
  )
  curve_edge(dag, from = "x", to = "y", curvature = 0.6)
}

curved_plotters <- list(
  ggdag_paths = function(dag) ggdag_paths(dag, from = "x", to = "y"),
  ggdag_adjustment_set = function(dag) ggdag_adjustment_set(dag),
  ggdag_adjust = function(dag) ggdag_adjust(dag, "z"),
  ggdag_equivalent_class = function(dag) ggdag_equivalent_class(dag)
)

for (plotter_name in names(curved_plotters)) {
  local({
    plotter <- curved_plotters[[plotter_name]]

    test_that(
      paste0(plotter_name, "() reports a curvature the ggraph engine drops"),
      {
        withr::local_options(ggdag.edge_engine = "ggraph")

        expect_warning(
          plotter(curved_analysis_dag()),
          class = "ggdag_edge_curvature_warning"
        )
      }
    )

    test_that(
      paste0(plotter_name, "() draws that curvature quietly under ggarrow"),
      {
        withr::local_options(ggdag.edge_engine = "ggarrow")

        expect_no_warning(plotter(curved_analysis_dag()))
      }
    )
  })
}

# -- the curvature option reaches the ggraph arc layers -----------------------

test_that("geom_dag() bends its ggraph arcs by the curvature option", {
  withr::local_options(ggdag.edge_engine = "ggraph")

  p <- ggplot(test_dag, aes_dag()) + geom_dag(edge_type = "arc")

  # one arc layer draws the directed edges and one the bidirected edges
  expect_equal(unique(arc_edge_strengths(p$layers)), ggdag_option("curvature"))
  expect_equal(unique(arc_edge_strengths(p$layers)), 0.3)
})

test_that("a set curvature option moves the ggraph arcs geom_dag() draws", {
  withr::local_options(ggdag.edge_engine = "ggraph")
  local_ggdag_option_state()
  ggdag_options_set(curvature = 0.5)

  p <- ggplot(test_dag, aes_dag()) + geom_dag(edge_type = "arc")

  expect_equal(unique(arc_edge_strengths(p$layers)), 0.5)
})

test_that("geom_dag_edges() bends its bidirected arc by the curvature option", {
  local_ggdag_option_state()

  expect_equal(arc_edge_strengths(geom_dag_edges()), ggdag_option("curvature"))
  expect_equal(arc_edge_strengths(geom_dag_edges()), 0.3)

  ggdag_options_set(curvature = 0.5)

  expect_equal(arc_edge_strengths(geom_dag_edges()), 0.5)
})

test_that("the diagonal edge type keeps ggraph's own strength", {
  withr::local_options(ggdag.edge_engine = "ggraph")
  local_ggdag_option_state()
  ggdag_options_set(curvature = 0.5)

  p <- ggplot(test_dag, aes_dag()) + geom_dag(edge_type = "diagonal")
  diagonals <- purrr::keep(
    p$layers,
    \(layer) inherits(layer$stat, "StatEdgeDiagonal")
  )

  expect_equal(diagonals[[1]]$stat_params$strength, 1)
})

test_that("both edge engines read one plot's curvature option", {
  local_ggdag_option_state()
  ggdag_options_set(curvature = 0.45)

  ggraph_arcs <- ggplot(test_dag, aes_dag()) +
    geom_dag(edge_type = "arc", edge_engine = "ggraph")
  ggarrow_arcs <- ggplot(test_dag, aes_dag()) +
    geom_dag(edge_type = "arc", edge_engine = "ggarrow")

  expect_equal(
    unique(arc_edge_strengths(ggraph_arcs$layers)),
    unique(arrow_arc_curvatures(ggarrow_arcs$layers))
  )
  expect_equal(unique(arc_edge_strengths(ggraph_arcs$layers)), 0.45)
})

# -- edge caps sync to the node layer in either layer order -------------------

built_edge_cap <- function(plot) {
  built <- ggplot2::ggplot_build(plot)
  for (i in seq_along(plot$layers)) {
    if (!inherits(plot$layers[[i]]$geom, "GeomDAGEdgePath")) {
      next
    }
    caps <- built$data[[i]]$start_cap
    if (is.null(caps)) {
      return(NA_real_)
    }
    # a ggraph circle geometry stores its diameter as `width`
    return(unique(vapply(
      caps,
      function(cap) unclass(cap)$width / 2,
      numeric(1)
    )))
  }
  NA_real_
}

test_that("edge caps sync to the node layer whichever order the layers arrive", {
  tidy_dag <- tidy_dagitty(dagify(y ~ x, z ~ x))

  nodes_first <- ggplot(tidy_dag, aes_dag()) +
    geom_dag_point(size = 24) +
    geom_dag_edges_link()
  edges_first <- ggplot(tidy_dag, aes_dag()) +
    geom_dag_edges_link() +
    geom_dag_point(size = 24)

  expect_equal(built_edge_cap(nodes_first), 11)
  # the order every layer-by-layer example uses; the caps must still sync
  expect_equal(built_edge_cap(edges_first), 11)
})

test_that("an edge layer inside a geom_dag() layer list still syncs its caps", {
  tidy_dag <- tidy_dagitty(dagify(y ~ x, z ~ x))

  # geom_dag() hands back a bare list of layers; an edge layer arriving that
  # way has to go through the same cap injection as a standalone one
  p <- ggplot(tidy_dag, aes_dag()) +
    geom_dag_point(size = 32) +
    structure(list(geom_dag_edges_link()), class = "geom_dag_layers")

  expect_equal(built_edge_cap(p), 14)
})

test_that("one stored edge layer reads each plot it joins", {
  tidy_dag <- tidy_dagitty(dagify(y ~ x, z ~ x))
  edge_layer <- geom_dag_edges_link()

  with_nodes <- ggplot(tidy_dag, aes_dag()) +
    geom_dag_point(size = 32) +
    edge_layer
  without_nodes <- ggplot(tidy_dag, aes_dag()) + edge_layer

  expect_equal(built_edge_cap(with_nodes), 14)

  # the second plot has no node layer, so its caps stay at the geom default
  expect_equal(built_edge_cap(without_nodes), 8)
  expect_null(without_nodes$layers[[1]]$mapping$start_cap)
  # and the stored layer is still the blank one that was created
  expect_null(edge_layer$layer$mapping$start_cap)
})

# -- repel obstacles follow the geometry each edge is drawn with --------------

repel_obstacle_points <- function(plot) {
  stats <- vapply(plot$layers, function(l) class(l$stat)[1], character(1))
  index <- which(stats == "StatNodesRepel")[1]
  layer_rows <- ggplot2::layer_data(plot, index)
  layer_rows[
    layer_rows$label == "" & layer_rows[["point.size"]] == 0,
    c("x", "y")
  ]
}

repel_plot <- function(tidy_dag, edge_layer) {
  ggplot(tidy_dag, aes_dag()) +
    edge_layer +
    geom_dag_point() +
    geom_dag_label_repel(
      aes(label = name),
      seed = 1234,
      n_edge_points = 5,
      n_node_points = 0
    )
}

# how far each obstacle sits from the nearest point of the drawn edge path
distance_to_drawn_edges <- function(plot, obstacles) {
  drawn <- ggplot2::layer_data(plot, 1)
  vapply(
    seq_len(nrow(obstacles)),
    function(i) {
      min(sqrt(
        (drawn$x - obstacles$x[i])^2 + (drawn$y - obstacles$y[i])^2
      ))
    },
    numeric(1)
  )
}

test_that("repelled labels avoid drawn diagonal edges", {
  skip_if_slow()
  withr::local_seed(1234)
  tidy_dag <- tidy_dagitty(dagify(
    b ~ a,
    c ~ b,
    coords = list(x = c(a = 0, b = 1, c = 2), y = c(a = 0, b = 1, c = 0))
  ))

  p <- repel_plot(tidy_dag, geom_dag_edges_diagonal())
  obstacles <- repel_obstacle_points(p)

  expect_gt(nrow(obstacles), 0)
  expect_lt(max(distance_to_drawn_edges(p, obstacles)), 0.01)
})

test_that("repelled labels avoid drawn fan edges", {
  skip_if_slow()
  withr::local_seed(1234)
  tidy_dag <- tidy_dagitty(dagify(
    b ~ a,
    b ~ ~a,
    coords = list(x = c(a = 0, b = 2), y = c(a = 0, b = 0))
  ))

  p <- repel_plot(tidy_dag, geom_dag_edges_fan(spread = 2))
  obstacles <- repel_obstacle_points(p)

  # the two parallel edges fan out either side of the straight chord, so
  # obstacles pinned to the chord protect neither of them
  expect_gt(nrow(obstacles), 0)
  expect_gt(max(abs(obstacles$y)), 0.1)
  expect_lt(max(distance_to_drawn_edges(p, obstacles)), 0.01)
})

test_that("repel obstacles follow arcs through a transformed position scale", {
  withr::local_seed(1234)
  tidy_dag <- tidy_dagitty(dagify(
    b ~ a,
    c ~ b,
    coords = list(x = c(a = 1, b = 10, c = 100), y = c(a = 0, b = 0, c = 0))
  ))

  p <- repel_plot(tidy_dag, geom_dag_edges_arc(curvature = 0.6)) +
    scale_x_log10()
  obstacles <- repel_obstacle_points(p)

  # the arc bulges away from the chord; matching stat coordinates against the
  # untransformed data must not send the obstacles back onto the chord
  expect_gt(nrow(obstacles), 0)
  expect_gt(max(abs(obstacles$y)), 0.1)
})

test_that("geom_dag(size) scales node text along with everything else", {
  dag <- tidy_dagitty(dagify(y ~ x + z, x ~ z))

  p <- ggplot(dag, aes_dag()) +
    geom_dag(size = 2, node_size = 16, text_size = 4)

  node_layer <- layers_by_geom(p, "GeomDagPoint")[[1]]
  text_layer <- layers_by_geom(p, "GeomDagText")[[1]]

  expect_equal(node_layer$aes_params$size, 32)
  expect_equal(text_layer$aes_params$size, 8)
})

test_that("geom_dag(size) leaves text unscaled at size 1", {
  dag <- tidy_dagitty(dagify(y ~ x + z, x ~ z))

  p <- ggplot(dag, aes_dag()) + geom_dag(text_size = 4)
  text_layer <- layers_by_geom(p, "GeomDagText")[[1]]

  expect_equal(text_layer$aes_params$size, 4)
})

test_that("geom_dag(size) scales text in the rendered plot", {
  dag <- tidy_dagitty(dagify(y ~ x + z, x ~ z))

  expect_doppelganger(
    "geom_dag() at size 2 scales its text",
    ggplot(dag, aes_dag()) + geom_dag(size = 2)
  )
})

test_that("the edge geoms silently drop missing values by default", {
  edge_geoms <- list(
    geom_dag_edges = geom_dag_edges,
    geom_dag_edges_link = geom_dag_edges_link,
    geom_dag_edges_arc = geom_dag_edges_arc,
    geom_dag_edges_diagonal = geom_dag_edges_diagonal,
    geom_dag_edges_fan = geom_dag_edges_fan
  )

  # a terminal node's row carries a missing `xend`, so the edge layers drop
  # missing values without a warning; the documentation says so
  for (edge_geom in edge_geoms) {
    expect_true(formals(edge_geom)$na.rm)
  }

  expect_false(formals(geom_dag_collider_edges)$na.rm)
})

test_that("geom_dag() errors when the plot maps no DAG aesthetics", {
  dag <- tidy_dagitty(dagify(y ~ x + z, x ~ z))

  expect_error(
    ggplot2::ggplot_build(ggplot(dag) + geom_dag()),
    class = "ggdag_missing_error"
  )

  expect_error(
    ggplot2::ggplot_build(ggplot(pull_dag_data(dag)) + geom_dag()),
    class = "ggdag_missing_error"
  )

  expect_ggdag_error(ggplot2::ggplot_build(ggplot(dag) + geom_dag()))
})

test_that("geom_dag() errors when the plot maps only some DAG aesthetics", {
  dag <- tidy_dagitty(dagify(y ~ x + z, x ~ z))

  expect_error(
    ggplot2::ggplot_build(
      ggplot(dag, aes(x = .data$x, y = .data$y)) + geom_dag()
    ),
    class = "ggdag_missing_error"
  )

  expect_ggdag_error(ggplot2::ggplot_build(
    ggplot(dag, aes(x = .data$x, y = .data$y)) + geom_dag()
  ))
})

test_that("geom_dag() accepts a plot mapped with aes_dag()", {
  dag <- tidy_dagitty(dagify(y ~ x + z, x ~ z))

  p <- ggplot(dag, aes_dag()) + geom_dag()
  expect_no_error(ggplot2::ggplot_build(p))

  # the fast path: a layer whose aesthetics are already mapped is added
  # unwrapped, rather than through a `setup_layer()` override
  expect_equal(
    unique(vapply(p$layers, function(layer) class(layer)[[1]], character(1))),
    "LayerInstance"
  )
})

test_that("geom_dag(use_edges = FALSE) asks only for the node aesthetics", {
  dag <- tidy_dagitty(dagify(y ~ x + z, x ~ z))

  expect_no_error(ggplot2::ggplot_build(
    ggplot(dag, aes(x = .data$x, y = .data$y)) + geom_dag(use_edges = FALSE)
  ))

  # the node, text, and label layers still need somewhere to sit
  expect_error(
    ggplot2::ggplot_build(ggplot(dag) + geom_dag(use_edges = FALSE)),
    class = "ggdag_missing_error"
  )
})

test_that("geom_dag() sees the DAG aesthetics mapped after it", {
  dag <- tidy_dagitty(dagify(y ~ x + z, x ~ z))

  expect_no_error(ggplot2::ggplot_build(ggplot(dag) + geom_dag() + aes_dag()))
})

# -- bidirected edges draw two heads under every edge type ------------------

# For each edge layer of `p`: the directions of the edges it draws and the
# number of heads it draws on each, one for an arrow at one end and two for an
# arrow at both ends or a ggarrow layer with fins.
edge_layer_heads <- function(p) {
  dag_data <- p$data
  if (is.tidy_dagitty(dag_data)) {
    dag_data <- pull_dag_data(dag_data)
  }
  out <- list()
  for (layer in p$layers) {
    heads <- if (inherits(layer$geom, "GeomDAGEdgePath")) {
      if (identical(as.integer(layer$geom_params$arrow$ends), 3L)) 2 else 1
    } else if (
      inherits(
        layer$geom,
        c("GeomDAGArrow", "GeomDAGArrowCurve", "GeomDAGRoutedArrow")
      )
    ) {
      1 + !is.null(layer$geom_params$arrow$fins)
    } else {
      next
    }
    rows <- if (inherits(layer$data, "waiver")) {
      dag_data
    } else {
      edge_layer_data(layer, dag_data)
    }
    # a routed layer carries every row and marks the ones it draws
    if (".ggdag_draw" %in% names(rows)) {
      rows <- rows[rows$.ggdag_draw, , drop = FALSE]
    }
    rows <- rows[!is.na(rows$to), , drop = FALSE]
    if (nrow(rows) == 0) {
      next
    }
    out[[length(out) + 1]] <- data.frame(
      direction = as.character(rows$direction),
      heads = heads
    )
  }
  do.call(rbind, out)
}

test_that("bidirected edges draw a head at both ends under every edge type", {
  skip_if_slow()
  dag <- dagify(y ~ x + z, x ~ z, y ~ ~z)
  check <- function(p, label) {
    drawn <- edge_layer_heads(p)
    expect_setequal(drawn$direction, c("->", "<->"))
    expect_true(all(drawn$heads[drawn$direction == "<->"] == 2), label = label)
    expect_true(all(drawn$heads[drawn$direction == "->"] == 1), label = label)
  }
  for (engine in c("ggraph", "ggarrow")) {
    for (type in c("link_arc", "link", "arc", "diagonal")) {
      label <- paste(engine, type)
      check(ggdag(dag, edge_type = type, edge_engine = engine), label)
      check(
        ggdag_adjust(dag, var = "x", edge_type = type, edge_engine = engine),
        paste("ggdag_adjust()", label)
      )
    }
  }
  check(
    ggdag(
      dag,
      edge_type = "link",
      edge_engine = "ggarrow",
      edge_route = "spline"
    ),
    "routed ggarrow link"
  )
})
