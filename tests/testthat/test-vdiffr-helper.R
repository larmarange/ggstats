test_that("expect_doppelganger() is skipped when vdiffr tests are disabled", {
  old <- Sys.getenv("VDIFFR_RUN_TESTS", unset = NA)
  Sys.setenv(VDIFFR_RUN_TESTS = "false")
  on.exit(
    if (is.na(old)) {
      Sys.unsetenv("VDIFFR_RUN_TESTS")
    } else {
      Sys.setenv(VDIFFR_RUN_TESTS = old)
    },
    add = TRUE
  )
  skipped <- FALSE
  tryCatch(
    expect_doppelganger("diag", graphics::plot(1)),
    skip = function(e) skipped <<- TRUE
  )
  expect_true(skipped)
})
