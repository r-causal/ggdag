# This file is part of the standard setup for testthat.
# It is recommended that you do not modify it.
#
# Where should you do additional test configuration?
# Learn more about the roles of various files in:
# * https://r-pkgs.org/testing-design.html#sec-tests-files-overview
# * https://testthat.r-lib.org/articles/special-files.html

library(testthat)
library(ggdag)

# On CRAN the suite runs in one process. There the main process of the
# parallel runner spends almost as much CPU collecting its workers' results as
# the workers spend running the tests, so running in parallel nearly doubles
# the CPU time without making the check finish sooner.
if (
  !identical(Sys.getenv("NOT_CRAN"), "true") &&
    identical(Sys.getenv("TESTTHAT_PARALLEL"), "")
) {
  Sys.setenv(TESTTHAT_PARALLEL = "false")
}

test_check("ggdag")
