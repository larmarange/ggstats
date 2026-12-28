# The decision is made at call time (and not at package installation time)
# because the library path may differ between the installation of the package
# and the execution of the tests (e.g. R CMD check --as-cran installs the
# package with a restricted library path, where Suggests are not available).
expect_doppelganger <- function(...) {
  if (
    requireNamespace("vdiffr", quietly = TRUE) &&
      utils::packageVersion("testthat") >= "3.0.3" &&
      !identical(Sys.getenv("VDIFFR_RUN_TESTS"), "false")
  ) {
    vdiffr::expect_doppelganger(...)
  } else {
    # Otherwise, skip the test
    testthat::skip("vdiffr not run.")
  }
}
