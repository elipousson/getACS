test_that("with_purrr_parent_error() signals the error from .f", {
  f <- function(x) {
    if (x == 2) {
      cli::cli_abort("Bad element.", class = "getACS_test_error")
    }
    x
  }

  err <- expect_error(
    with_purrr_parent_error(purrr::map(1:3, f)),
    class = "getACS_test_error"
  )
  expect_false(inherits(err, "purrr_error_indexed"))

  expect_error(
    with_purrr_parent_error(purrr::map2(1:3, 1:3, \(x, y) f(x))),
    class = "getACS_test_error"
  )
  expect_error(
    with_purrr_parent_error(purrr::pmap(list(x = 1:3), f)),
    class = "getACS_test_error"
  )

  # Base errors (as from tidycensus) are signalled unchanged too
  err <- expect_error(
    with_purrr_parent_error(purrr::map(1:2, \(x) stop("Base error."))),
    "Base error."
  )
  expect_false(inherits(err, "purrr_error_indexed"))

  expect_identical(
    with_purrr_parent_error(purrr::map(c(1L, 3L), f)),
    list(1L, 3L)
  )
})
