# Where the automatic label placer leaves a label it cannot place clear.
#
# A label with no admissible spot is left on its least-bad one, and a box
# over a node hides the node, where one over an edge or another label leaves
# the node to be read. So a label left violating sits clear of the nodes and
# inside the panel whenever it has such a spot that leaves every resolved
# label as it is, and the resolved labels keep every property.

test_that("a label left unresolved is drawn off the nodes when it can be", {
  skip_on_cran()
  skip_if_not_installed("ragg")

  # long labels at 4 x 3 leave most of these labels unresolved, and each of
  # them has a spot clear of every node and inside the panel that no resolved
  # label holds
  scenes <- list(
    list(seed = 6, n = 10),
    list(seed = 5, n = 14)
  )
  for (scene in scenes) {
    dag <- random_label_dag(scene$seed, scene$n, style = "long")
    name <- sprintf("%d long labels, seed %d", scene$n, scene$seed)
    drawn <- label_property_draw(
      ggdag(dag, use_labels = TRUE) + theme_dag(),
      c(4, 3)
    )
    expect_label_properties(
      drawn,
      name,
      unname(label_property_expected(label(dag)))
    )
    panel <- drawn$panels[[1]]
    faults <- label_property_faults(panel)
    unresolved <- panel$counts > 0
    expect_gt(sum(unresolved), 0)
    expect_identical(
      faults$text[faults$box_node & unresolved],
      character(),
      label = paste(name, "unresolved labels over a node")
    )
    expect_false(any(faults$any & !unresolved), label = name)
  }
})
