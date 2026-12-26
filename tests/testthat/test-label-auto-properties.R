# Properties of the automatic label placement, checked on drawn plots.
#
# Each block draws plots on an off-screen device and checks them with the
# harness in helper-label-properties.R, which measures every label against
# the drawing with geometry of its own. Whatever the input, a drawn plot:
#
# - places every label clear of the other labels, the nodes, the panel
#   border, and the drawn edges, with a leader that runs through no other
#   node and no other label's box, or reports that label as unresolved, by
#   its row;
# - warns once when it leaves a label unresolved, naming every such label,
#   and says when labels were left out under `max.overlaps`;
# - draws every label the allowance keeps, at the box the engine placed it
#   in, with the leader the documented rule gives, and is given every label
#   that is not blank;
# - places its labels the same way however often it is drawn, whatever the
#   state of the random number generator, and in a fresh session.
#
# The blocks that always run keep to small DAGs and a few devices. The wide
# grids, the dense graphs of 50, 200, and 1000 nodes, and the fresh-session
# check run only when GGDAG_RUN_PERF_TESTS is "1", except the 200- and
# 1000-node graphs, which wait for GGDAG_RUN_HEAVY_LABEL_TESTS. A single
# block can be run on its own with
#   testthat::test_file("tests/testthat/test-label-auto-properties.R",
#     desc = "<the block's description>")
# after `pkgload::load_all()`.

property_plot <- function(dag, geom = geom_dag_label_auto, ...) {
  ggplot2::ggplot(dag, aes_dag()) +
    geom_dag_edges() +
    geom_dag_point() +
    geom(...) +
    theme_dag()
}

expected_labels <- function(dag) {
  unname(label_property_expected(label(dag)))
}

# The number of labels a drawn plot reports as unresolved, over its panels.
n_reported <- function(drawn) {
  sum(vapply(drawn$panels, function(panel) sum(panel$counts > 0), numeric(1)))
}

# The labels of each panel of a faceted plot: every panel of `plot` draws
# every labelled node of `dag`. The panels are counted from the plot's
# layout, not from the label layer.
expected_panel_labels <- function(plot, dag) {
  n_panels <- nrow(ggplot2::ggplot_build(plot)$layout$layout)
  rep(list(expected_labels(dag)), n_panels)
}

# Random DAGs -------------------------------------------------------------------

test_that("random DAGs keep every label property", {
  skip_on_cran()
  skip_if_not_installed("ragg")

  cases <- list(
    list(seed = 1, n = 8, style = "short", size = c(5, 4), roomy = TRUE),
    list(seed = 2, n = 8, style = "long", size = c(5, 4)),
    list(seed = 3, n = 8, style = "multiline", size = c(5, 4)),
    list(seed = 4, n = 10, style = "mixed", size = c(3, 3))
  )
  for (case in cases) {
    dag <- random_label_dag(case$seed, case$n, style = case$style)
    name <- sprintf(
      "seed %d, %d %s labels at %g x %g",
      case$seed,
      case$n,
      case$style,
      case$size[[1]],
      case$size[[2]]
    )
    drawn <- label_property_draw(
      ggdag(dag, use_labels = TRUE) + theme_dag(),
      case$size
    )
    expect_label_properties(drawn, name, expected_labels(dag))
    if (isTRUE(case$roomy)) {
      expect_identical(n_reported(drawn), 0, label = paste(name, "reported"))
    }
  }
})

test_that("a box over a node is reported when nothing else is wrong with it", {
  skip_on_cran()
  skip_if_not_installed("ragg")

  # at 3 x 3 the tenth label of this DAG is left over two nodes, with its box
  # clear of the edges, the other boxes, and the panel border, and its
  # leader crossing nothing, so only the node hits can report it
  dag <- random_label_dag(1, 12, style = "short")
  drawn <- label_property_draw(
    ggdag(dag, use_labels = TRUE) + theme_dag(),
    c(3, 3)
  )
  expect_label_properties(drawn, "node hits at 3 x 3", expected_labels(dag))
  panel <- drawn$panels[[1]]
  faults <- label_property_faults(panel)
  without_nodes <- label_box_overlap_counts(
    label_property_boxes(panel),
    panel$nodes[0, ],
    panel$edges,
    panel$bounds
  )
  node_only <- which(
    faults$box_node &
      !faults$leader_node &
      !faults$leader_box &
      without_nodes == 0
  )
  expect_gt(length(node_only), 0)
  expect_true(all(panel$counts[node_only] > 0))
})

test_that("a leader keeps the node clearance from the nodes it passes", {
  # a node's disc is drawn with its outline stroke a little past the radius
  # the engine models it with, so a leader that only clears the modelled
  # radius can still touch the drawn node
  for (square in c(FALSE, TRUE)) {
    nodes <- data.frame(
      x = c(0, 10),
      y = c(0, 0),
      radius = 6,
      outline = 6,
      square = square
    )
    crossings <- function(offset) {
      leader_node_crossings(0, offset, 20, offset, nodes, own = 1)
    }
    expect_identical(crossings(6 + label_node_clearance / 2), 1L)
    expect_identical(crossings(6 + 2 * label_node_clearance), 0L)
  }
})

test_that("a box spilling the panel is reported when nothing else is wrong with it", {
  skip_on_cran()
  skip_if_not_installed("ragg")

  # one node and a label far wider than the panel: the box clears the node
  # and there is nothing else to hit, so only the spill can report it
  one <- dagitty::dagitty("dag { a }")
  text <- paste(rep("Wide label", 12), collapse = " ")
  label(one) <- c(a = text)
  drawn <- label_property_draw(ggdag(one, use_labels = TRUE), c(3, 3))
  expect_label_properties(drawn, "panel spill at 3 x 3", text)
  panel <- drawn$panels[[1]]
  faults <- label_property_faults(panel)
  expect_true(faults$outside)
  expect_false(faults$box_node || faults$box_box || faults$box_ink)
  expect_false(faults$leader_node || faults$leader_box)
  expect_identical(n_reported(drawn), 1)
  expect_length(drawn$warnings, 1)
  expect_identical(panel$drawn$texts$label, text)
})

test_that("random DAGs keep every label property across sizes and styles", {
  skip_on_cran()
  skip_if_not_installed("ragg")
  skip_unless_label_property_perf()

  sizes <- list(c(3, 3), c(4, 3), c(7, 5), c(12, 9))
  for (seed in 1:4) {
    for (n in c(6, 12, 20)) {
      for (style in c("short", "long", "multiline", "mixed")) {
        dag <- random_label_dag(seed, n, style = style)
        plot <- ggdag(dag, use_labels = TRUE) + theme_dag()
        for (size in sizes) {
          name <- sprintf(
            "seed %d, %d %s labels at %g x %g",
            seed,
            n,
            style,
            size[[1]],
            size[[2]]
          )
          drawn <- label_property_draw(plot, size)
          expect_label_properties(drawn, name, expected_labels(dag))
        }
      }
    }
  }
})

test_that("every automatic label geom keeps the label properties", {
  skip_on_cran()
  skip_if_not_installed("ragg")

  dag <- random_label_dag(5, 9, style = "mixed")
  geoms <- list(
    geom_dag_label_auto = geom_dag_label_auto,
    geom_dag_label_auto2 = geom_dag_label_auto2,
    geom_dag_text_auto = geom_dag_text_auto
  )
  for (name in names(geoms)) {
    drawn <- label_property_draw(property_plot(dag, geoms[[name]]), c(4, 3))
    expect_label_properties(drawn, name, expected_labels(dag))
  }
})

# Determinism ---------------------------------------------------------------------

test_that("a plot places its labels identically on every draw and RNG state", {
  skip_on_cran()
  skip_if_not_installed("ragg")

  dag <- random_label_dag(6, 7, style = "long")
  plot <- ggdag(dag, use_labels = TRUE) + theme_dag()
  placements <- list(
    withr::with_seed(
      1,
      label_property_placement(label_property_draw(
        plot,
        c(5, 4)
      ))
    ),
    withr::with_seed(2, {
      stats::runif(100)
      label_property_placement(label_property_draw(plot, c(5, 4)))
    }),
    withr::with_preserve_seed({
      if (exists(".Random.seed", envir = globalenv())) {
        rm(".Random.seed", envir = globalenv())
      }
      label_property_placement(label_property_draw(plot, c(5, 4)))
    })
  )
  expect_identical(placements[[2]], placements[[1]])
  expect_identical(placements[[3]], placements[[1]])
})

# The placements a fresh R session draws for `scenes`, a list of calls that
# each build a plot and a size, with the package loaded from source when the
# tests run from source and from the library otherwise.
fresh_session_placements <- function(scenes) {
  root <- normalizePath(test_path("..", ".."), mustWork = FALSE)
  helpers <- normalizePath(test_path(), mustWork = TRUE)
  scenes_file <- tempfile(fileext = ".rds")
  out_file <- tempfile(fileext = ".rds")
  script <- tempfile(fileext = ".R")
  on.exit(unlink(c(scenes_file, out_file, script)), add = TRUE)
  saveRDS(scenes, scenes_file)
  writeLines(
    c(
      sprintf("root <- %s", deparse(root)),
      sprintf("helpers <- %s", deparse(helpers)),
      "if (file.exists(file.path(root, 'DESCRIPTION')) &&",
      "  requireNamespace('pkgload', quietly = TRUE)) {",
      "  suppressMessages(pkgload::load_all(root, quiet = TRUE))",
      "} else {",
      "  library(ggdag)",
      "  testthat::source_test_helpers(helpers, env = globalenv())",
      "}",
      sprintf("scenes <- readRDS(%s)", deparse(scenes_file)),
      "out <- lapply(scenes, function(scene) {",
      "  withCallingHandlers(",
      "    label_property_placement(label_property_draw(",
      "      eval(scene$plot), scene$size",
      "    )),",
      "    ggdag_label_unresolved_warning = function(cnd) {",
      "      invokeRestart('muffleWarning')",
      "    }",
      "  )",
      "})",
      sprintf("saveRDS(out, %s)", deparse(out_file))
    ),
    script
  )
  status <- system2(
    file.path(R.home("bin"), "Rscript"),
    c("--vanilla", shQuote(script)),
    stdout = FALSE,
    stderr = FALSE
  )
  expect_identical(status, 0L)
  readRDS(out_file)
}

test_that("a fresh session places the labels exactly as this one does", {
  skip_on_cran()
  skip_if_not_installed("ragg")
  skip_unless_label_property_perf()

  scenes <- list(
    list(
      plot = quote(
        ggdag(random_label_dag(6, 9, style = "long"), use_labels = TRUE) +
          theme_dag()
      ),
      size = c(5, 4)
    ),
    list(
      plot = quote(
        ggdag(random_label_dag(8, 14, style = "mixed"), use_labels = TRUE) +
          theme_dag()
      ),
      size = c(4, 3)
    ),
    list(
      plot = quote(withr::with_options(
        list(ggdag.edge_engine = "ggarrow", ggdag.edge_route = "spline"),
        ggdag(random_label_dag(9, 12, style = "short"), use_labels = TRUE)
      )),
      size = c(6, 4)
    )
  )
  here <- lapply(scenes, function(scene) {
    withCallingHandlers(
      label_property_placement(label_property_draw(
        eval(scene$plot),
        scene$size
      )),
      ggdag_label_unresolved_warning = function(cnd) rlang::cnd_muffle(cnd)
    )
  })
  for (session in 1:2) {
    expect_identical(fresh_session_placements(scenes), here)
  }
})

# Giving up -----------------------------------------------------------------------

test_that("labels over the allowance are left out, named, and the rest stay put", {
  skip_on_cran()
  skip_if_not_installed("ragg")

  dag <- random_label_dag(2, 14, style = "long")
  kept_all <- label_property_draw(property_plot(dag), c(3, 3))
  expect_label_properties(kept_all, "max.overlaps = Inf", expected_labels(dag))
  everything <- kept_all$panels[[1]]
  expect_gt(sum(everything$counts > 0), 0)

  for (allowance in c(0, 1)) {
    drawn <- label_property_draw(
      property_plot(dag, max.overlaps = allowance),
      c(3, 3)
    )
    name <- paste("max.overlaps =", allowance)
    expect_label_properties(drawn, name, expected_labels(dag))
    panel <- drawn$panels[[1]]
    # placement is not run again without the labels left out
    expect_identical(panel$placed, everything$placed, label = name)
    expect_identical(
      panel$counts > allowance,
      everything$counts > allowance,
      label = name
    )
    expect_identical(
      nrow(panel$drawn$texts),
      sum(everything$counts <= allowance),
      label = name
    )
    if (allowance == 0) {
      # the allowance of 0 leaves out exactly the labels reported as
      # unresolved
      expect_identical(
        panel$drawn$texts$label,
        everything$drawn_text[everything$counts == 0]
      )
    }
  }
})

test_that("the warning names every label it leaves unresolved, however many", {
  names <- sprintf("Label %02d", 1:30)
  cnd <- rlang::catch_cnd(
    warn_unresolved_labels(names, names[1:25]),
    classes = "ggdag_label_unresolved_warning"
  )
  message <- gsub("\\s+", " ", conditionMessage(cnd))
  for (name in names) {
    expect_match(message, paste0("\"", name, "\""), fixed = TRUE)
  }
})

test_that("a crowded plot of many distinct labels names every one it gives up", {
  skip_on_cran()
  skip_if_not_installed("ragg")
  skip_unless_label_property_perf()

  # every one of the words is a label of its own
  dag <- random_label_dag(3, length(label_property_words), p = 0.15)
  label(dag) <- stats::setNames(
    label_property_words,
    paste0("v", seq_along(label_property_words))
  )
  drawn <- label_property_draw(
    property_plot(dag, max.overlaps = 0),
    c(3, 3)
  )
  expect_gt(sum(drawn$panels[[1]]$counts > 0), 20)
  expect_label_properties(drawn, "24 labels at 3 x 3", label_property_words)
})

test_that("a label left out under one name is not taken for every label of it", {
  # two labels share a text: one is drawn on the ink and one is left out, so
  # the warning cannot say that every label it names was left out
  tree <- list(
    name = "only",
    unresolved = c("Alcohol", "Alcohol"),
    dropped = "Alcohol",
    draw = new_label_draw(1)
  )
  cnd <- rlang::catch_cnd(
    report_unresolved_labels(tree),
    classes = "ggdag_label_unresolved_warning"
  )
  message <- gsub("\\s+", " ", conditionMessage(cnd))
  # the numbers count labels, the list names their texts once
  expect_match(
    message,
    "2 labels could not be placed clear of the drawing: \"Alcohol\".",
    fixed = TRUE
  )
  expect_match(message, "1 of them was left out", fixed = TRUE)
  expect_match(message, "max.overlaps = 0", fixed = TRUE)

  # fourteen labels over two texts, thirteen unresolved and twelve of those
  # left out
  tree <- list(
    name = "only",
    unresolved = rep(c("Alcohol", "Diet"), c(7, 6)),
    dropped = rep(c("Alcohol", "Diet"), c(6, 6)),
    draw = new_label_draw(1)
  )
  message <- gsub(
    "\\s+",
    " ",
    conditionMessage(rlang::catch_cnd(
      report_unresolved_labels(tree),
      classes = "ggdag_label_unresolved_warning"
    ))
  )
  expect_match(
    message,
    "13 labels could not be placed clear of the drawing: \"Alcohol\" and \"Diet\".",
    fixed = TRUE
  )
  expect_match(message, "12 of them were left out", fixed = TRUE)
  expect_match(message, ": \"Alcohol\" and \"Diet\".", fixed = TRUE)

  # the same holds across the panels of one draw
  draw <- new_label_draw(2)
  report_unresolved_labels(list(
    name = "first",
    unresolved = "Alcohol",
    dropped = character(),
    draw = draw
  ))
  cnd <- rlang::catch_cnd(
    report_unresolved_labels(list(
      name = "second",
      unresolved = "Alcohol",
      dropped = "Alcohol",
      draw = draw
    )),
    classes = "ggdag_label_unresolved_warning"
  )
  expect_match(
    gsub("\\s+", " ", conditionMessage(cnd)),
    "2 labels could not be placed clear of the drawing: \"Alcohol\". x 1 of them was left out",
    fixed = TRUE
  )
})

# Label text ------------------------------------------------------------------------

test_that("empty, missing, blank, and duplicated labels keep the properties", {
  skip_on_cran()
  skip_if_not_installed("ragg")

  dag <- dagify(
    y ~ x + m + a + b,
    m ~ x,
    a ~ x,
    b ~ m,
    labels = c(
      x = "Exposure",
      m = "Exposure",
      y = "",
      a = NA,
      b = "  \n"
    )
  )
  drawn <- label_property_draw(ggdag(dag, use_labels = TRUE), c(4, 3))
  expect_label_properties(drawn, "blank labels", c("Exposure", "Exposure"))
  expect_identical(
    drawn$panels[[1]]$drawn$texts$label,
    c("Exposure", "Exposure")
  )
})

test_that("plotmath labels are parsed, measured, and placed as expressions", {
  skip_on_cran()
  skip_if_not_installed("ragg")

  dag <- dagify(
    y ~ x + z,
    x ~ z,
    labels = c(x = "beta[1]", y = "hat(Y)^2", z = "sqrt(gamma[i])")
  )
  expect_no_warning(geom_dag_label_auto(parse = TRUE))
  for (geom in list(geom_dag_label_auto, geom_dag_text_auto)) {
    expect_error(geom(parse = NA), class = "ggdag_type_error")
    expect_error(geom(parse = "yes"), class = "ggdag_type_error")
  }

  plot <- property_plot(dag, parse = TRUE)
  drawn <- label_property_draw(plot, c(5, 4))
  expect_label_properties(drawn, "plotmath labels")

  panel <- drawn$panels[[1]]
  open_label_property_device("ragg", c(5, 4))
  for (i in seq_along(panel$text)) {
    expression <- parse(text = panel$text[[i]])
    expect_true(is.expression(expression))
    as_math <- grid::textGrob(expression, gp = panel$gp[[i]])
    as_text <- grid::textGrob(panel$text[[i]], gp = panel$gp[[i]])
    width <- grid::convertWidth(grid::grobWidth(as_math), "mm", TRUE)
    # the box is the expression's, not the source text's
    expect_equal(
      panel$labels$width[[i]] - 2 * panel$padding[[1]],
      width,
      tolerance = 1e-6
    )
    expect_false(isTRUE(all.equal(
      width,
      grid::convertWidth(grid::grobWidth(as_text), "mm", TRUE)
    )))
  }
})

test_that("a plotmath label of several expressions warns that only the first is drawn", {
  skip_on_cran()
  skip_if_not_installed("ragg")

  dag <- dagify(y ~ x, labels = c(x = "alpha\nbeta", y = "gamma"))
  plot <- property_plot(dag, parse = TRUE)
  expect_warning(
    drawn <- label_property_draw(plot, c(4, 3)),
    # named as written, the line break escaped
    "\"alpha\\nbeta\"",
    fixed = TRUE,
    class = "ggdag_label_parse_warning"
  )
  expect_identical(
    drawn$panels[[1]]$drawn$texts$label[[1]],
    "alpha"
  )
  # a label that is one expression says nothing
  expect_no_warning(label_property_draw(
    property_plot(
      dagify(y ~ x, labels = c(x = "alpha", y = "beta[2]")),
      parse = TRUE
    ),
    c(4, 3)
  ))
})

test_that("the unresolved warning does not suggest wrapping a parsed label", {
  for (dropped in list(character(), "Exposure")) {
    for (unresolved in list("Exposure", c("Exposure", "Outcome"))) {
      parsed <- conditionMessage(rlang::catch_cnd(
        warn_unresolved_labels(unresolved, dropped, parse = TRUE),
        classes = "ggdag_label_unresolved_warning"
      ))
      expect_no_match(parsed, "wrap")
      plain <- conditionMessage(rlang::catch_cnd(
        warn_unresolved_labels(unresolved, dropped),
        classes = "ggdag_label_unresolved_warning"
      ))
      expect_match(plain, "wrap")
    }
  }

  # a draw of parsed labels hands that on
  tree <- list(
    name = "only",
    unresolved = "beta[1]",
    dropped = character(),
    params = list(parse = TRUE),
    draw = new_label_draw(1)
  )
  expect_no_match(
    conditionMessage(rlang::catch_cnd(
      report_unresolved_labels(tree),
      classes = "ggdag_label_unresolved_warning"
    )),
    "wrap"
  )
})

# Facets, coordinates, and small graphs ------------------------------------------

property_six_dag <- function() {
  dagify(
    y ~ x + m + c1 + c2,
    m ~ x,
    x ~ c1 + c2,
    c2 ~ u,
    exposure = "x",
    outcome = "y",
    labels = c(
      x = "Exposure",
      y = "Outcome",
      m = "Mediator",
      c1 = "Confounder one",
      c2 = "Confounder two",
      u = "Unmeasured"
    )
  )
}

test_that("faceted quick plots keep the label properties in every panel", {
  skip_on_cran()
  skip_if_not_installed("ragg")

  dag <- property_six_dag()
  scenes <- list(
    paths = function() ggdag_paths(dag, use_labels = TRUE),
    adjustment_set = function() ggdag_adjustment_set(dag, use_labels = TRUE),
    equivalent_dags = function() ggdag_equivalent_dags(dag, use_labels = TRUE)
  )
  for (name in names(scenes)) {
    plot <- scenes[[name]]()
    expected <- expected_panel_labels(plot, dag)
    drawn <- label_property_draw(plot, c(7, 5))
    expect_length(drawn$panels, length(expected))
    expect_label_properties(drawn, name, expected)
  }
})

test_that("faceted quick plots keep the label properties at every size", {
  skip_on_cran()
  skip_if_not_installed("ragg")
  skip_unless_label_property_perf()

  dag <- property_six_dag()
  scenes <- list(
    paths = function() ggdag_paths(dag, use_labels = TRUE),
    adjustment_set = function() {
      ggdag_adjustment_set(dag, use_labels = TRUE, use_text = FALSE)
    },
    equivalent_dags = function() ggdag_equivalent_dags(dag, use_labels = TRUE)
  )
  for (name in names(scenes)) {
    for (size in list(c(4, 3), c(10, 7))) {
      plot <- scenes[[name]]()
      expected <- expected_panel_labels(plot, dag)
      drawn <- label_property_draw(plot, size)
      expect_length(drawn$panels, length(expected))
      expect_label_properties(
        drawn,
        sprintf("%s at %g x %g", name, size[[1]], size[[2]]),
        expected
      )
    }
  }
})

test_that("flipped and fixed coordinates keep the label properties", {
  skip_on_cran()
  skip_if_not_installed("ragg")

  dag <- random_label_dag(3, 8, style = "short")
  coords <- list(
    flip = ggplot2::coord_flip(),
    fixed = ggplot2::coord_fixed(),
    fixed_tall = ggplot2::coord_fixed(ratio = 3)
  )
  # every label of this DAG finds a clear spot at 5 x 4 except under the
  # tall fixed ratio, which squeezes the panel to a strip
  roomy <- c(flip = TRUE, fixed = TRUE, fixed_tall = FALSE)
  for (name in names(coords)) {
    drawn <- label_property_draw(property_plot(dag) + coords[[name]], c(5, 4))
    expect_label_properties(drawn, name, expected_labels(dag))
    if (roomy[[name]]) {
      expect_identical(n_reported(drawn), 0, label = paste(name, "reported"))
    }
  }
})

test_that("a single node and isolated nodes keep the label properties", {
  skip_on_cran()
  skip_if_not_installed("ragg")

  one <- dagitty::dagitty("dag { a }")
  label(one) <- c(a = "The only node")
  drawn <- label_property_draw(ggdag(one, use_labels = TRUE), c(3, 3))
  expect_label_properties(drawn, "single node", "The only node")
  expect_identical(drawn$panels[[1]]$drawn$texts$label, "The only node")
  expect_identical(n_reported(drawn), 0)

  isolated <- dagitty::dagitty("dag { a b c d a -> b }")
  label(isolated) <- c(
    a = "Alpha",
    b = "Beta",
    c = "Isolated gamma",
    d = "Isolated delta"
  )
  drawn <- label_property_draw(ggdag(isolated, use_labels = TRUE), c(4, 3))
  expect_label_properties(
    drawn,
    "isolated nodes",
    c("Alpha", "Beta", "Isolated gamma", "Isolated delta")
  )
  expect_identical(n_reported(drawn), 0)
})

# Dense graphs. The 200- and 1000-node cases take far longer than the other
# slow cases, even with the work budget stopping their placement, so they run
# only when GGDAG_RUN_HEAVY_LABEL_TESTS is "1". All three are checked for
# the properties only.
dense_label_case <- function(n, size) {
  dag <- random_label_dag(n, n, p = 3 / n, style = "short")
  drawn <- label_property_draw(
    ggdag(dag, use_labels = TRUE) + theme_dag(),
    size
  )
  expect_label_properties(
    drawn,
    sprintf("%d nodes at %g x %g", n, size[[1]], size[[2]]),
    expected_labels(dag)
  )
}

test_that("a dense graph of 50 nodes keeps the label properties", {
  skip_on_cran()
  skip_if_not_installed("ragg")
  skip_unless_label_property_perf()
  dense_label_case(50, c(7, 5))
})

test_that("a dense graph of 200 nodes keeps the label properties", {
  skip_on_cran()
  skip_if_not_installed("ragg")
  skip_unless_heavy_label_tests()
  dense_label_case(200, c(12, 9))
})

test_that("a dense graph of 1000 nodes keeps the label properties", {
  skip_on_cran()
  skip_if_not_installed("ragg")
  skip_unless_heavy_label_tests()
  dense_label_case(1000, c(12, 9))
})

# Devices ----------------------------------------------------------------------------

# The width of each label text an SVG file draws, in millimetres, as the
# device recorded it: svglite writes the advance it measured for every line
# of text as `textLength`, in points of 1/72 inch.
svg_text_widths <- function(file) {
  svg <- paste(readLines(file, warn = FALSE), collapse = "\n")
  elements <- regmatches(
    svg,
    gregexpr("<text[^>]*textLength='[0-9.]+px'[^>]*>[^<]*</text>", svg)
  )[[1]]
  text <- sub(".*>([^<]*)</text>$", "\\1", elements)
  length <- as.numeric(sub(".*textLength='([0-9.]+)px'.*", "\\1", elements))
  stats::setNames(length / 72 * 25.4, text)
}

test_that("label boxes are the text extents of the device the plot is drawn on", {
  skip_on_cran()
  skip_if_not_installed("ragg")
  skip_if_not_installed("vdiffr")

  dag <- random_label_dag(11, 8, style = "multiline")
  plot <- ggdag(dag, use_labels = TRUE) + theme_dag()
  for (device in c("ragg", "png", "svglite", "pdf")) {
    file <- open_label_property_device(device, c(6, 4))
    gtable <- ggplot2::ggplot_gtable(ggplot2::ggplot_build(plot))
    drawn <- force_label_property(gtable)
    expect_label_properties(drawn, device, expected_labels(dag))
    panel <- drawn$panels[[1]]
    # the box the engine placed is the drawn text, measured on this device,
    # plus the padding on either side
    expect_equal(
      panel$labels$width,
      panel$drawn$texts$width + 2 * panel$padding[[1]],
      tolerance = 1e-9,
      label = paste(device, "box widths")
    )
    expect_equal(
      panel$labels$height,
      panel$drawn$texts$height + 2 * panel$padding[[2]],
      tolerance = 1e-9,
      label = paste(device, "box heights")
    )
    if (identical(device, "svglite")) {
      # the file is written when the device closes
      grid::grid.draw(gtable)
      grDevices::dev.off()
      recorded <- svg_text_widths(file)
      for (i in seq_along(panel$drawn_text)) {
        lines <- strsplit(panel$drawn_text[[i]], "\n", fixed = TRUE)[[1]]
        expect_true(all(lines %in% names(recorded)), label = lines[[1]])
        # svglite writes the advance to a hundredth of a point
        expect_lt(
          abs(
            panel$labels$width[[i]] -
              2 * panel$padding[[1]] -
              max(recorded[lines])
          ),
          0.01 / 72 * 25.4,
          label = paste("svglite width of", panel$text[[i]])
        )
      }
    }
  }
})

test_that("labels keep the properties at every resolution and device size", {
  skip_on_cran()
  skip_if_not_installed("ragg")
  skip_if_not_installed("vdiffr")
  skip_unless_label_property_perf()

  dag <- random_label_dag(12, 12, style = "mixed")
  plot <- ggdag(dag, use_labels = TRUE) + theme_dag()
  for (res in c(72, 150, 300)) {
    for (size in list(c(3, 3), c(4, 3), c(7, 5), c(12, 9))) {
      drawn <- label_property_draw(plot, size, res = res)
      expect_label_properties(
        drawn,
        sprintf("ragg at %d dpi, %g x %g", res, size[[1]], size[[2]]),
        expected_labels(dag)
      )
    }
  }
  for (device in c("png", "svglite", "pdf")) {
    for (size in list(c(3, 3), c(7, 5), c(12, 9))) {
      drawn <- label_property_draw(plot, size, device = device)
      expect_label_properties(
        drawn,
        sprintf("%s at %g x %g", device, size[[1]], size[[2]]),
        expected_labels(dag)
      )
    }
  }
})

test_that("a built plot drawn again at another size places its labels anew", {
  skip_on_cran()
  skip_if_not_installed("ragg")

  # roomy at 7 x 5, crowded at 4 x 3, so the first draw warns about nothing
  dag <- random_label_dag(3, 10, style = "long")
  plot <- ggdag(dag, use_labels = TRUE) + theme_dag()
  gtable <- local({
    open_label_property_device("ragg", c(7, 5))
    gtable <- ggplot2::ggplot_gtable(ggplot2::ggplot_build(plot))
    first <- force_label_property(gtable)
    expect_label_properties(first, "first draw at 7 x 5", expected_labels(dag))
    expect_length(first$warnings, 0)
    gtable
  })

  open_label_property_device("pdf", c(4, 3))
  second <- force_label_property(gtable)
  expect_label_properties(second, "second draw at 4 x 3", expected_labels(dag))
  panel <- second$panels[[1]]
  expect_lt(panel$width, 120)
  expect_gt(sum(panel$counts > 0), 0)
  expect_equal(
    panel$labels$width,
    panel$drawn$texts$width + 2 * panel$padding[[1]],
    tolerance = 1e-9
  )

  # forcing the same grobs again on this device places them the same way,
  # and the draw that has warned stays quiet
  third <- force_label_property(gtable)
  expect_label_properties(
    third,
    "third draw at 4 x 3",
    expected_labels(dag),
    warned_before = TRUE
  )
  expect_identical(
    label_property_placement(third),
    label_property_placement(second)
  )

  # and the placement is the one a plot built and drawn afresh on this
  # device and size gets, not the one the first draw made
  fresh <- label_property_draw(plot, c(4, 3), device = "pdf")
  expect_identical(
    label_property_placement(second),
    label_property_placement(fresh)
  )
})

# Routed edges -----------------------------------------------------------------------

test_that("labels keep clear of the routed edges as they are drawn", {
  skip_on_cran()
  skip_if_not_installed("ragg")
  skip_if_not_installed("ggarrow")

  # the edge from x to y is blocked by m, so it is routed around it
  blocked <- dagify(
    y ~ x + m,
    m ~ x,
    w ~ x,
    labels = c(x = "Exposure", m = "Mediator", y = "Outcome", w = "Side"),
    coords = list(
      x = c(x = 0, m = 1, y = 2, w = 1),
      y = c(x = 0, m = 0, y = 0, w = 1)
    )
  )
  dags <- list(blocked = blocked, random = random_label_dag(9, 7, p = 0.4))
  for (route in c("spline", "orthogonal")) {
    withr::local_options(list(
      ggdag.edge_engine = "ggarrow",
      ggdag.edge_route = route
    ))
    for (name in names(dags)) {
      drawn <- label_property_draw(
        ggdag(dags[[name]], use_labels = TRUE),
        c(5, 4)
      )
      where <- paste(name, route)
      expect_label_properties(drawn, where, expected_labels(dags[[name]]))
      ink <- drawn$panels[[1]]$ink
      expect_gt(length(ink), 0)
      if (identical(name, "blocked")) {
        # the routed edge leaves the chord the straight engine would draw
        bent <- vapply(
          ink,
          function(path) {
            last <- nrow(path)
            chord <- prop_segment_point_dist(
              path$x,
              path$y,
              path$x[[1]],
              path$y[[1]],
              path$x[[last]],
              path$y[[last]]
            )
            max(chord) > 1
          },
          logical(1)
        )
        expect_true(any(bent), label = paste(where, "routes a detour"))
      }
    }
  }
})
