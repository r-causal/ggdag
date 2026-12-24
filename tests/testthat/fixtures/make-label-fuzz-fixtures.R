# Regenerates two fixtures of placements of the synthetic problems of
# helper-label-fuzz.R.
#
# label-fuzz-placements.rds holds the placements that the engine of commit
# 12a4bb51, before the work budget and the fallback off the nodes, gives two
# problems whose leaders reach across the angle of -pi, where a blocked range
# of leader angles has to wrap around the circle. With no budget and no
# fallback, the current engine must place them the same way, which
# test-label-auto-engine.R checks.
#
# label-fuzz-fallback.rds holds the current engine's placements of five
# problems in which the fallback moves a label off the nodes, checked in
# test-label-auto-fallback.R, which also checks that each move leaves every
# resolved label as it is.
#
# Regenerate only when the placement of these problems is intended to
# change.
#
# Run non-interactively from the package root:
#   Rscript tests/testthat/fixtures/make-label-fuzz-fixtures.R

pkgload::load_all(".", quiet = TRUE)
source("tests/testthat/helper-label-fuzz.R")

old_source <- tempfile(fileext = ".R")
writeLines(
  system2("git", c("show", "12a4bb51:R/label_auto.R"), stdout = TRUE),
  old_source
)
old <- new.env(parent = asNamespace("ggdag"))
sys.source(old_source, envir = old)

seeds <- c(23, 33)
placements <- lapply(seeds, function(seed) {
  placed <- do.call(old$place_dag_labels, label_fuzz_scene(seed))
  placed[c("id", "x", "y", "anchor")]
})
names(placements) <- seeds

saveRDS(placements, "tests/testthat/fixtures/label-fuzz-placements.rds")

seeds <- c(16, 29, 39, 122, 980)
fallback <- lapply(seeds, function(seed) {
  placed <- do.call(place_dag_labels, label_fuzz_scene(seed))
  placed[c("id", "x", "y", "anchor")]
})
names(fallback) <- seeds

saveRDS(fallback, "tests/testthat/fixtures/label-fuzz-fallback.rds")
