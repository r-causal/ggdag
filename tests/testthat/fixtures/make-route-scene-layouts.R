# Regenerates tests/testthat/fixtures/route-scene-layouts.rds: the layouts the
# router's tests place the 22 canonical DAGs with, frozen so that those tests
# measure the router alone and do not move with the layout engine. Per DAG the
# file holds the layer ordering `order_layers()` gave (`ordering`), the
# coordinates `compute_time_ordered_layout()` gave (`coords`), and the
# coordinates `tidy_dagitty()` gave under `time_ordered_coords()`
# (`dag_coords`).
#
# The layouts are those of commit 06afcf7f, the layout engine the router was
# tuned against, so the script runs that commit's source and its test helpers,
# not the working tree's. Regenerate only when the router's scenes are meant to
# change, and then from the commit whose layouts they should take.
#
# Run non-interactively from the package root, with a checkout of the commit:
#   git worktree add ../ggdag-06afcf7f 06afcf7f
#   Rscript tests/testthat/fixtures/make-route-scene-layouts.R ../ggdag-06afcf7f
#   git worktree remove ../ggdag-06afcf7f

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 1) {
  stop("Give the path to a checkout of the layout commit, such as 06afcf7f.")
}
source_tree <- args[[1]]

pkgload::load_all(source_tree, quiet = TRUE, helpers = FALSE)
source(file.path(source_tree, "tests", "testthat", "helper-canonical-dags.R"))

dag_coords <- function(spec) {
  dag <- dagitty::dagitty(paste0("dag { ", paste(spec, collapse = "; "), " }"))
  tidy_dag <- withr::with_seed(
    1234,
    tidy_dagitty(dag, layout = time_ordered_coords())
  )
  coords <- dagitty::coordinates(pull_dag(tidy_dag))
  data.frame(
    name = names(coords$x),
    x = unname(coords$x),
    y = unname(coords$y[names(coords$x)]),
    stringsAsFactors = FALSE
  )
}

fixture <- lapply(canonical_dag_specs, function(spec) {
  edges <- canonical_dag_edges(spec)
  ordering <- canonical_order_layers(canonical_ordering_inputs(edges))
  list(
    ordering = list(layer_nodes = ordering$layer_nodes),
    coords = compute_time_ordered_layout(edges),
    dag_coords = dag_coords(spec)
  )
})

path <- file.path("tests", "testthat", "fixtures", "route-scene-layouts.rds")
saveRDS(fixture, path, version = 3)
cat("Wrote", path, "with", length(fixture), "canonical DAGs.\n")
