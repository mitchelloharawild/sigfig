test_that("from numbers", {
  expect_identical(as_sigfig(c(1.5, 2)), sigfig(c(1.5, 2)))
  expect_identical(as_sigfig(1:2), sigfig(1:2))
  x <- sigfig(1, dp = 2)
  expect_identical(as_sigfig(x), x)
  expect_identical(as_sigfig(NA), sigfig(NA))
  expect_error(as_sigfig(TRUE), class = "sigfig_error_type")
  expect_error(as_sigfig(list(1)), class = "sigfig_error_type")
})

test_that("from text", {
  skip_if_not_installed("vctrs")
  text <- c("3.20", "4", " -.5 ", "+1.20e3", "1e-3", "1.", NA, "", "Inf", "-inf", "NaN")
  x <- as_sigfig(text)
  expect_identical(as.double(x), c(3.2, 4, -0.5, 1200, 0.001, 1, NA, NA, Inf, -Inf, NaN))
  expect_identical(get_dp(x), c(2L, 0L, 1L, -1L, 3L, 0L, NA, NA, NA, NA, NA))
  expect_identical(vctrs::vec_cast("3.20", sigfig()), sigfig(3.2, dp = 2))
  for (bad in c("abc", "1,000", ".", "1e", "0x10", "1.2.3", "e5", "--1")) {
    expect_error(as_sigfig(bad), class = "sigfig_error_type")
  }
  expect_error(as_sigfig("1e-99999999999999999999"), "between")
  expect_length(as_sigfig(character()), 0)
})

test_that("round trips", {
  f <- c("3.20", "0.001", "-12.5", "7", "0.00", "123456789.12")
  expect_identical(format(as_sigfig(f)), f)
})

test_that("to other types", {
  skip_if_not_installed("vctrs")
  x <- sigfig(c(3.75, NA), dp = 1)
  expect_identical(as.double(x), c(3.75, NA))
  expect_identical(as.numeric(x), c(3.75, NA))
  expect_identical(as.integer(x), c(3L, NA))
  expect_identical(as.character(x), c("3.8", NA))
  expect_identical(vctrs::vec_cast(x, double()), c(3.75, NA))
  expect_identical(vctrs::vec_cast(x, character()), c("3.8", NA))
  expect_error(vctrs::vec_cast(x, integer()), class = "vctrs_error_cast_lossy")
  expect_identical(vctrs::vec_cast(sigfig(3, dp = 1), integer()), 3L)
})

test_that("common types", {
  skip_if_not_installed("vctrs")
  x <- sigfig()
  for (y in list(double(), integer(), NA, sigfig(1, dp = 1))) {
    expect_identical(vctrs::vec_ptype2(x, y), x)
    expect_identical(vctrs::vec_ptype2(y, x), x)
  }
  expect_error(vctrs::vec_ptype2(x, ""), class = "vctrs_error_incompatible_type")
  expect_error(vctrs::vec_ptype2(x, TRUE), class = "vctrs_error_incompatible_type")
})
