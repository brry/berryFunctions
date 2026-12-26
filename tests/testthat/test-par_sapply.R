testthat::test_that("par_sapply respects _R_CHECK_LIMIT_CORES_ via parallelly", {
  testthat::skip_if_not_installed("pbapply")
  testthat::skip_if_not_installed("parallelly")

  old_limit <- Sys.getenv("_R_CHECK_LIMIT_CORES_", unset = NA_character_)
  on.exit({
    if (is.na(old_limit)) Sys.unsetenv("_R_CHECK_LIMIT_CORES_")
    else Sys.setenv("_R_CHECK_LIMIT_CORES_" = old_limit)
  }, add = TRUE)
  Sys.setenv("_R_CHECK_LIMIT_CORES_" = "TRUE")

  res <- par_sapply(1:4, sqrt, pb = FALSE)
  testthat::expect_equal(res, sqrt(1:4))
})

testthat::test_that("par_sapply respects options(mc.cores) when parallelly is available", {
  testthat::skip_if_not_installed("pbapply")
  testthat::skip_if_not_installed("parallelly")

  old_opts <- options(mc.cores = 1L)
  on.exit(options(old_opts), add = TRUE)

  pids <- par_sapply(1:4, function(x) Sys.getpid(), pb = FALSE)
  testthat::expect_length(pids, 4L)
  testthat::expect_equal(length(unique(pids)), 1L)
})

testthat::test_that("par_sapply supports explicit nc and simplify = FALSE", {
  testthat::skip_if_not_installed("pbapply")

  res <- par_sapply(1:3, function(x) x + 10, nc = 1L, pb = FALSE, simplify = FALSE)
  testthat::expect_equal(res, list(11, 12, 13))
})
