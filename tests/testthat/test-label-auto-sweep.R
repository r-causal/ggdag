# The local-improvement sweeps of the automatic label placer.
#
# A sweep moves a label only on strict improvement, which does not rule out
# a cycle: labels whose boxes sit on each other's leaders can improve by
# moving in turn. The passes are capped, and a sweep that ends a pass on a
# placement an earlier pass ended on goes straight to the placement the cap
# would have stopped it on, doing none of the passes in between.

test_that("a sweep caught in a cycle stops where the pass cap would", {
  skip_on_cran()
  skip_if_not_installed("ragg")

  # the sweeps of this plot at 4 x 3 fall into a cycle of two passes, and 70
  # passes end on the same placement of the cycle as 10 do, for any period
  # that divides 60
  draw <- function() {
    plot <- withr::with_options(
      list(ggdag.layout = "time_ordered"),
      ggdag_parents(perf_ten_node_dag(), "y", use_labels = TRUE)
    )
    drawn <- label_property_draw(plot, c(4, 3))
    tree <- label_budget_trees(drawn$forced)[[1]]
    list(placed = drawn$panels[[1]]$placed, work = tree$work[["work"]])
  }
  capped <- draw()
  local_mocked_bindings(label_max_sweeps = 70L)
  longer <- draw()
  expect_identical(longer$placed, capped$placed)
  expect_identical(longer$work, capped$work)
})
