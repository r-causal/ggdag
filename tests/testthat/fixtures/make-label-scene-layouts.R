# Regenerates tests/testthat/fixtures/label-scene-layouts.rds: the
# coordinates of the label scenes in helper-label-perf.R that the
# time-ordered layout places (the ten-node, saturated, and 30-node DAGs),
# frozen so that the label tests measure the label engine alone and do not
# move with the layout engine. Per scene the file holds the node positions
# `x` and `y`, named by node, and the layout direction, as `tidy_dagitty()`
# under the time-ordered layout returned them for the two dagified scenes
# and `dag_saturate()` returned them for the saturated one.
#
# The coordinates are those of commit 06afcf7f, so the script runs that
# commit's source and its helper-label-perf.R, whose scenes are laid out
# live, not the working tree's. Regenerate only when the label scenes are
# meant to change, then regenerate fixtures/label-placements-7x5.rds with
# make-label-perf-fixtures.R.
#
# Run non-interactively from the package root, with a checkout of the commit:
#   git worktree add ../ggdag-06afcf7f 06afcf7f
#   Rscript tests/testthat/fixtures/make-label-scene-layouts.R ../ggdag-06afcf7f
#   git worktree remove ../ggdag-06afcf7f

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1) {
  stop("Give the path to a checkout of the layout commit, such as 06afcf7f.")
}
source_tree <- args[[1]]

pkgload::load_all(source_tree, quiet = TRUE, helpers = FALSE)

# The suite-wide state from helper-load_dag.R, which the tests run under.
set.seed(1234)
options(ggdag.layout = "time_ordered")

source(file.path(source_tree, "tests", "testthat", "helper-label-perf.R"))

scene_coords <- function(dag) {
  if (!is.tidy_dagitty(dag)) {
    dag <- tidy_dagitty(dag)
  }
  dag_data <- pull_dag_data(dag)
  dag_data <- dag_data[!duplicated(dag_data$name), ]
  coords <- list(
    x = stats::setNames(dag_data$x, dag_data$name),
    y = stats::setNames(dag_data$y, dag_data$name)
  )
  attr(coords, "layout_direction") <- layout_direction(dag)
  coords
}

fixture <- list(
  ten_node = scene_coords(perf_ten_node_dag()),
  saturated = scene_coords(perf_saturated_dag()),
  very_big = scene_coords(perf_very_big_dag())
)

path <- file.path("tests", "testthat", "fixtures", "label-scene-layouts.rds")
saveRDS(fixture, path, version = 3)
cat("Wrote", path, "with", length(fixture), "scenes.\n")
