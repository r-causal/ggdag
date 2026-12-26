# Skip a test that takes more than about half a second of CPU when it runs on
# CRAN, where the whole check has to finish in minutes. These tests draw plots
# on a device to measure what was drawn, or run the larger regression scenes of
# the router, the label placer, and the layout. A fast core of tests in every
# area still runs on CRAN, and every test runs wherever NOT_CRAN is set.
skip_if_slow <- function() {
  testthat::skip_on_cran()
}
