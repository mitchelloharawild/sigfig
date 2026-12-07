test_that("+, - and %% use the coarsest decimal places and full values", {
  z <- sigfig(3.2, dp = 1) + sigfig(4.12, dp = 2)
  expect_equal(as.double(z), 7.32)
  expect_identical(get_dp(z), 1L)
  expect_identical(format(z), "7.3")

  x <- sigfig(c(7.25, 8), dp = c(2, NA))
  y <- sigfig(c(2.5, 3), dp = c(1, NA))
  for (op in c("+", "-", "%%")) {
    f <- match.fun(op)
    expect_identical(f(x, y), sigfig(f(c(7.25, 8), c(2.5, 3)), dp = c(1, NA)))
    expect_identical(f(x, 2), sigfig(f(c(7.25, 8), 2), dp = c(2, NA)))
    expect_identical(f(2, x), sigfig(f(2, c(7.25, 8)), dp = c(2, NA)))
    expect_identical(f(2L, x), f(2, x))
    expect_identical(f(x, 1:2), sigfig(f(c(7.25, 8), 1:2), dp = c(2, NA)))
    expect_identical(f(x, sigfig(2, dp = 0)), sigfig(f(c(7.25, 8), 2), dp = 0))
  }
  expect_identical(-x, sigfig(c(-7.25, -8), dp = c(2, NA)))
  expect_identical(+x, x)
  expect_identical(get_dp(sigfig(1234, dp = -2) + sigfig(0.5, dp = 3)), -2L)
})

test_that("* and / use the fewest significant figures", {
  # Exact numbers scale the uncertainty
  expect_identical(sigfig(0.01, dp = 2) * 100, sigfig(1, dp = 0))
  expect_identical(100 * sigfig(0.01, dp = 2), sigfig(1, dp = 0))
  expect_identical(format(sigfig(3.2, dp = 1) * 2), "6.4")
  expect_identical(format(sigfig(3.2, dp = 1) * 1000), "3200")
  expect_identical(get_dp(sigfig(3.2, dp = 1) * 1000), -2L)
  expect_identical(format(sigfig(1200, dp = -2) * 1.5), "1800")

  z <- sigfig(1.5, 2) * sigfig(0.25, 2)
  expect_equal(as.double(z), 0.375)
  expect_identical(get_dp(z), 2L)
  expect_identical(format(z), "0.38")
  expect_identical(format(sigfig(0.1, dp = 1) * sigfig(0.1, dp = 1)), "0.01")
  expect_identical(format(sigfig(-1.5, 2) * sigfig(0.25, 2)), "-0.38")
  expect_identical(format(sigfig(-1.5, 2) * -4), "6.0")

  expect_identical(format(sigfig(10, 3) / 3), "3.33")
  expect_identical(format(sigfig(10, 3) / sigfig(3, 1)), "3")
  expect_identical(format(1 / sigfig(3, 2)), "0.33")
  expect_identical(format(sigfig(1, 2) / sigfig(-8, 4)), "-0.12")

  # The result's magnitude once rounded: 9.96 to 2 figures is 10
  expect_identical(format(sigfig(4.98, 2) * 2), "10")
  expect_identical(get_dp(sigfig(4.98, 2) * 2), 0L)
  expect_identical(format(sigfig(9.96, 3) * sigfig(1, 2)), "10")
  # The operand's magnitude once rounded: 0.996 to 2 dp is 1.00 (3 figures)
  expect_identical(get_dp(sigfig(0.996, dp = 2) * 3), 2L)

  # Exact operands only
  expect_identical(sigfig(1.5) * sigfig(2), sigfig(3))
  expect_identical(sigfig(1.5) * 2, sigfig(3))

  # Elementwise, recycling size 1
  x <- sigfig(c(1.5, 2.25, 300, 4), dp = c(1, 2, -2, NA))
  expect_identical(get_dp(x * sigfig(2, 2)), c(1L, 1L, -2L, 1L))
  expect_identical(get_dp(sigfig(2, 2) * x), c(1L, 1L, -2L, 1L))
  expect_identical(get_dp(x * c(1, 10, 100, 1000)), c(1L, 1L, -4L, NA))
  expect_identical(get_dp(x / c(1, 10, 100, 1000)), c(1L, 3L, 0L, NA))
})

test_that("* and / agree with a reference implementation", {
  set.seed(42)
  n <- 2000
  a <- signif(runif(n, -1, 1) * 10^sample(-8:8, n, TRUE), sample(1:6, n, TRUE))
  b <- signif(runif(n, -1, 1) * 10^sample(-8:8, n, TRUE), sample(1:6, n, TRUE))
  # Boundaries of magnitude, for operands and results
  a <- c(a, 9.96, 0.996, 99.95, 9.9949, 1, 10, 0.001, 999.5, -9.96)
  b <- c(b, 1, 3, 1, 1, 9.99, 0.1, 1000, 1, 1)
  n <- length(a)
  x <- sigfig(a, dp = sample(0:9, n, TRUE))
  y <- sigfig(b, sf = sample(1:6, n, TRUE))
  ok <- sigfig_round(a, get_dp(x)) != 0
  for (op in c("*", "/")) {
    f <- match.fun(op)
    w <- f(a, b)
    expect_identical(get_dp(f(x, y))[ok], ref_product_dp(x, y, w)[ok])
    expect_identical(get_dp(f(x, 7))[ok], ref_product_dp(x, sigfig(7), f(a, 7))[ok])
  }
})

test_that("* and / agree with a reference across all magnitudes", {
  set.seed(3)
  n <- 20000
  a <- runif(n, 1, 10) * 10^sample(-300:300, n, TRUE)
  b <- runif(n, 1, 10) * 10^sample(-5:5, n, TRUE)
  x <- sigfig(a, sf = sample(1:15, n, TRUE))
  y <- sigfig(b, sf = sample(1:15, n, TRUE))
  for (op in c("*", "/")) {
    w <- match.fun(op)(a, b)
    ok <- is.finite(w) & abs(w) > 1e-290
    expect_identical(get_dp(match.fun(op)(x, y))[ok], ref_product_dp(x, y, w)[ok])
  }
})

test_that("zeros scale their absolute uncertainty", {
  zero <- sigfig(0.04, dp = 1)
  expect_identical(format(zero), "0.0")
  # 0.0 +/- 0.05 times 1000 is within 50 of 0
  expect_identical(get_dp(zero * 1000), -2L)
  expect_identical(format(zero * 1000), "0")
  expect_identical(get_dp(1000 * zero), -2L)
  expect_identical(get_dp(zero * 15), -1L)
  expect_identical(get_dp(zero * 5), 0L)
  expect_identical(get_dp(zero * 0.5), 1L)
  expect_identical(get_dp(zero * -1000), -2L)
  expect_identical(get_dp(sigfig(-0.04, dp = 1) * 1000), -2L)
  # The other operand as rounded
  expect_identical(get_dp(zero * sigfig(14.6, 2)), -1L)
  expect_identical(get_dp(zero * sigfig(0.04, dp = 2)), 2L)
  # Both zero: the coarsest
  expect_identical(get_dp(zero * sigfig(0.001, dp = 2)), 1L)
  # An exact zero product
  expect_identical(get_dp(zero * 0), 1L)
  expect_identical(sigfig(0) * sigfig(2.5, 2), sigfig(0, dp = 1))
  # Dividing a zero
  expect_identical(get_dp(zero / 15), 2L)
  expect_identical(get_dp(zero / 1000), 4L)
  expect_identical(format(zero / 1000), "0.0000")
  expect_identical(get_dp(zero / sigfig(0.25, 2)), 0L)
  # Dividing by a zero: the coarsest
  expect_identical(get_dp(sigfig(2, 3) / zero), 1L)
  expect_identical(get_dp(sigfig(2, 3) / sigfig(0.004, dp = 2)), 2L)
  expect_identical(get_dp(2 / zero), 1L)
  # Zeros have no significant figures to clamp
  expect_identical(get_dp(sigfig(0.4, dp = 0) * 1e6), -6L)
})

test_that("decimal places stay within limits", {
  expect_identical(get_dp(sigfig(1e-300, dp = 1100) * 1e-20), 1100L)
  expect_identical(get_dp(sigfig(0, dp = 1100) * 1e-300), 1100L)
  expect_identical(get_dp(sigfig(0, dp = -1100) * 1e300), -1100L)
  expect_identical(get_dp(sigfig(1e300, sf = 1) * 1e8), -308L)
  expect_identical(get_dp(sigfig(5e-324, dp = 1000) * 2), 999L)
})

test_that("non-finite values have the coarsest decimal places", {
  x <- sigfig(1, dp = 2)
  expect_identical(x * NA, sigfig(NA, dp = 2))
  expect_identical(x * NaN, sigfig(NaN, dp = 2))
  expect_identical(x * Inf, sigfig(Inf, dp = 2))
  expect_identical(x / 0, sigfig(Inf, dp = 2))
  expect_identical(sigfig(0, dp = 1) / 0, sigfig(NaN, dp = 1))
  expect_identical(2 / sigfig(Inf, dp = 1), sigfig(0, dp = 1))
  expect_identical(sigfig(Inf, dp = 1) * sigfig(2, dp = 3), sigfig(Inf, dp = 1))
  expect_identical(sigfig(NA, dp = 1) * x, sigfig(NA, dp = 1))
  expect_identical(x * NA_integer_, sigfig(NA, dp = 2))
  expect_identical(sigfig(1e308, dp = -300) * 10, sigfig(Inf, dp = -300))
})

test_that("%/% divides and has at most 0 decimal places", {
  expect_identical(sigfig(7.25, 3) %/% sigfig(2.5, 2), sigfig(2, dp = 0))
  expect_identical(sigfig(1234.5, 5) %/% 7, sigfig(176, dp = 0))
  expect_identical(sigfig(1234, dp = -2) %/% 7, sigfig(176, dp = -1))
  expect_identical(format(sigfig(1234, dp = -2) %/% 7), "180")
  expect_identical(sigfig(0.04, dp = 1) %/% 0.001, sigfig(40, dp = -2))
  expect_identical(sigfig(7) %/% 2, sigfig(3))
  expect_identical(sigfig(7, dp = 1) %/% 0, sigfig(Inf, dp = 0))
})

test_that("^ keeps the significant figures of the base", {
  expect_identical(sigfig(2, 2)^3, sigfig(8, dp = 1))
  expect_identical(format(sigfig(2, 2)^0.5), "1.4")
  expect_identical(format(sigfig(-2, 2)^3), "-8.0")
  expect_identical(format(sigfig(3.16, 3)^2), "9.99")
  expect_identical(format(sigfig(3.17, 3)^2), "10.0")
  expect_identical(get_dp(sigfig(12, 2)^-1), 3L)
  # A zero base keeps its decimal places
  expect_identical(get_dp(sigfig(0.04, dp = 1)^2), 1L)
  # An exact base, as exp(): significant figures are the exponent's dp
  expect_identical(format(10^sigfig(2.5, dp = 1)), "300")
  expect_identical(format(10^sigfig(2.5, dp = 2)), "320")
  expect_identical(format(2^sigfig(10, dp = 3)), "1020")
  expect_identical(format(10^sigfig(250, dp = -1)), paste0("1", strrep("0", 250)))
  # Both known: exp(y * log(x))
  expect_identical(sigfig(2, 2)^sigfig(3, 2), sigfig(8, dp = 0))
  expect_identical(format(sigfig(2, 4)^sigfig(3, 4)), "8.00")
  expect_identical(get_dp(sigfig(0.04, dp = 1)^sigfig(2, 2)), 1L)
  # log(1.00) is 0.000, a zero
  expect_identical(get_dp(sigfig(1, 3)^sigfig(2, 2)), 1L)
  # Exact
  expect_identical(sigfig(2)^3, sigfig(8))
  expect_identical(sigfig(1.5, 2)^NA, sigfig(NA, dp = 1))
})

test_that("missing values", {
  x <- sigfig(1, dp = 2)
  expect_identical(x + NA, sigfig(NA, dp = 2))
  expect_identical(NA + x, sigfig(NA, dp = 2))
  expect_identical(x + NA_integer_, sigfig(NA, dp = 2))
  expect_identical(format(sigfig(NA, dp = 0) + x), "NA")
})

test_that("sizes", {
  x <- sigfig(1:3, dp = 1)
  expect_error(x + sigfig(), class = "vctrs_error_incompatible_size")
  expect_length(sigfig(1) + sigfig(), 0)
  expect_length(sigfig() + 1, 0)
  expect_error(x + 1:2, class = "vctrs_error_incompatible_size")
  expect_identical(x + c(a = 1), sigfig(2:4, dp = 1))
})

test_that("unsupported", {
  x <- sigfig(1, dp = 1)
  expect_error(x + "a", class = "vctrs_error_incompatible_op")
  expect_error("a" + x, class = "vctrs_error_incompatible_op")
  expect_error(x + TRUE, class = "vctrs_error_incompatible_op")
  expect_error(x & x, class = "vctrs_error_incompatible_op")
  expect_error(!x, class = "vctrs_error_incompatible_op")
  expect_error(vctrs::vec_arith("+", x, factor("a")), class = "vctrs_error_incompatible_op")
  expect_error(x + matrix(1), "dimensions")
})

test_that("summaries", {
  x <- sigfig(c(1.25, 2.5, 4), dp = c(2, 1, NA))
  expect_identical(sum(x), sigfig(7.75, dp = 1))
  expect_identical(sum(x, 1, sigfig(2, dp = 0)), sigfig(10.75, dp = 0))
  # 2.5 has the fewest significant figures
  expect_identical(prod(x), sigfig(12.5, dp = 0))
  expect_identical(format(prod(x)), "12")
  expect_identical(prod(x, 10), sigfig(125, dp = -1))
  expect_identical(prod(sigfig(c(2, 3))), sigfig(6))
  expect_identical(prod(sigfig()), sigfig(1))
  expect_identical(prod(sigfig(c(1.25, NA), dp = c(2, 0)), na.rm = TRUE), sigfig(1.25, dp = 2))
  expect_identical(get_dp(prod(sigfig(c(1.25, NA), dp = c(2, 0)))), 0L)
  # A zero scales its uncertainty by the other elements
  expect_identical(get_dp(prod(sigfig(c(2.5, 0.04, 1000), dp = c(1, 1, NA)))), -3L)
  expect_identical(mean(x), sigfig(7.75 / 3, dp = 1))
  expect_identical(mean(x, trim = 0.4), sigfig(2.5, dp = 1))
  expect_identical(min(x), sigfig(1.25, dp = 1))
  expect_identical(max(x), sigfig(4, dp = 1))
  expect_identical(range(x), sigfig(c(1.25, 4), dp = 1))
  expect_identical(median(x), sigfig(2.5, dp = 1))
  expect_identical(quantile(x, c(0, 1)), sigfig(c(1.25, 4), dp = 1))
  expect_identical(sum(sigfig(1:2)), sigfig(3))
  expect_identical(sum(sigfig()), sigfig(0))
  y <- sigfig(c(1.25, NA), dp = c(2, 0))
  expect_true(is.na(sum(y)))
  expect_identical(sum(y, na.rm = TRUE), sigfig(1.25, dp = 2))
  expect_identical(mean(y, na.rm = TRUE), sigfig(1.25, dp = 2))
  expect_identical(median(y, na.rm = TRUE), sigfig(1.25, dp = 2))
  expect_identical(median(y), sigfig(NA, dp = 0))
  expect_error(any(x), "not supported")
  expect_error(quantile(y), "missing")
  expect_warning(min(sigfig()), "Inf")
})

test_that("cumulative", {
  x <- sigfig(c(3, 1.25, 2.5, 4), dp = c(NA, 2, 1, 3))
  p <- c(NA, 2, 1, 1)
  expect_identical(cumsum(x), sigfig(cumsum(c(3, 1.25, 2.5, 4)), dp = p))
  # Each product by the rule for *
  expect_identical(cumprod(x), sigfig(cumprod(c(3, 1.25, 2.5, 4)), dp = c(NA, 2, 1, 0)))
  expect_identical(
    get_dp(cumprod(sigfig(c(1.5, 2.25, 0.01, 1000), dp = c(1, 2, 1, NA)))),
    c(1L, 1L, 0L, -3L)
  )
  expect_identical(get_dp(cumprod(sigfig(c(2, NA, 3), dp = 1))), c(1L, 1L, 1L))
  expect_identical(cummin(x), sigfig(c(3, 1.25, 1.25, 1.25), dp = p))
  expect_identical(cummax(x), sigfig(c(3, 3, 3, 4), dp = p))
})

test_that("math", {
  x <- sigfig(c(4, -2.75, 1234), dp = c(1, NA, -2))
  expect_identical(abs(x), sigfig(c(4, 2.75, 1234), dp = c(1, NA, -2)))
  expect_identical(sqrt(x[1]), sigfig(2, dp = 1))
  expect_identical(sign(x), sigfig(c(1, -1, 1)))
  expect_identical(floor(x), sigfig(c(4, -3, 1234), dp = c(0, NA, -2)))
  expect_identical(ceiling(x), sigfig(c(4, -2, 1234), dp = c(0, NA, -2)))
  expect_identical(trunc(x), sigfig(c(4, -2, 1234), dp = c(0, NA, -2)))
  expect_identical(is.finite(x / 0), rep(FALSE, 3))
  expect_identical(is.infinite(x / 0), rep(TRUE, 3))
  expect_identical(is.nan(sigfig(c(NaN, NA), dp = 1)), c(TRUE, FALSE))
})

test_that("rounding", {
  x <- sigfig(c(1234.567, 1.5, 1234), dp = c(3, NA, -2))
  expect_identical(round(x), sigfig(c(1235, 2, 1234), dp = c(0, 0, -2)))
  expect_identical(round(x, 1), sigfig(c(1234.6, 1.5, 1234), dp = c(1, 1, -2)))
  expect_identical(round(x, c(2, 0, -3)), sigfig(c(1234.57, 2, 1000), dp = c(2, 0, -3)))
  expect_identical(signif(sigfig(c(9.96, 0, 1234.567), dp = 3), 2), sigfig(c(10, 0, 1200), dp = c(0, 3, -2)))
  expect_error(round(x, 1:2), class = "vctrs_error_incompatible_size")
  expect_error(round(x, NA), "missing")
  expect_length(round(sigfig()), 0)
})

test_that("values match base arithmetic", {
  set.seed(4)
  a <- c(runif(100, -1e3, 1e3), NA, NaN, Inf, -Inf, 0, -0, 1e308, 5e-324)
  b <- c(rev(a)[-1], 3)
  x <- sigfig(a, dp = 2)
  y <- sigfig(b)
  for (op in c("+", "-", "*", "/", "^", "%%", "%/%")) {
    # Modulus of huge numbers warns of lost accuracy
    f <- function(e1, e2) suppressWarnings(match.fun(op)(e1, e2))
    expect_identical(as.double(f(x, y)), f(a, b))
    expect_identical(as.double(f(x, 2.5)), f(a, 2.5))
    expect_identical(as.double(f(-1.5, x)), f(-1.5, a))
    expect_identical(as.double(f(x[1], y)), f(a[1], b))
  }
  expect_identical(is.na(x), is.na(a))
  expect_identical(is.nan(x), is.nan(a))
  expect_true(anyNA(x))
  expect_false(anyNA(x[1:3]))
})

test_that("other functions keep the significant figures", {
  expect_identical(format(sqrt(sigfig(2, 3))), "1.41")
  expect_identical(format(sqrt(sigfig(16, dp = 0))), "4.0")
  expect_identical(format(sqrt(sigfig(99.9, 3))), "9.99")
  expect_identical(format(sqrt(sigfig(99.96, 3))), "10.0")
  expect_identical(format(sin(sigfig(1.57, 3))), "1.00")
  expect_identical(format(cos(sigfig(1.0472, 3))), "0.500")
  expect_identical(format(atan(sigfig(1, 2))), "0.79")
  expect_identical(format(gamma(sigfig(5, 2))), "24")
  expect_identical(format(cospi(sigfig(0.25, 2))), "0.71")
  expect_identical(format(tanh(sigfig(-2, 1))), "-1")
  # Zero has no significant figures, and keeps its decimal places
  expect_identical(get_dp(sqrt(sigfig(0.04, dp = 1))), 1L)
  expect_identical(get_dp(sin(sigfig(0, dp = 2))), 2L)
  # Exact, missing and non-finite
  expect_identical(sqrt(sigfig(4)), sigfig(2))
  expect_warning(y <- sqrt(sigfig(c(-1, NA, Inf), dp = 1)), "NaN")
  expect_identical(get_dp(y), c(1L, 1L, 1L))
  expect_identical(get_dp(sqrt(sigfig(c(2, 1e6, 3), dp = c(NA, -3, 2)))), c(NA, 0L, 2L))
})

test_that("logarithms have the argument's significant figures as dp", {
  expect_identical(format(log10(sigfig(1234, 4))), "3.0913")
  expect_identical(format(log10(sigfig(2e5, 1))), "5.3")
  expect_identical(format(log(sigfig(2.5, 2))), "0.92")
  expect_identical(format(log2(sigfig(8, 1))), "3.0")
  expect_identical(log(sigfig(8, 1), 2), log2(sigfig(8, 1)))
  expect_identical(get_dp(log(sigfig(1200, dp = -2))), 2L)
  expect_identical(get_dp(log10(sigfig(0.996, dp = 2))), 3L)
  # log1p() from 1 + x
  expect_identical(format(log1p(sigfig(0.5, 1))), "0.41")
  expect_identical(format(log1p(sigfig(-0.96, dp = 2))), "-3.2")
  expect_identical(get_dp(log1p(sigfig(1e-10, dp = 12))), 13L)
  expect_identical(get_dp(log1p(sigfig(-0.999, dp = 2))), 2L)
  # Zeros, negatives, exact, missing
  expect_warning(y <- log(sigfig(c(0.04, -1, NA, 0), dp = c(1, 1, 1, 2))), "NaN")
  expect_identical(get_dp(y), c(1L, 1L, 1L, 2L))
  expect_identical(log10(sigfig(100)), sigfig(2))
})

test_that("exp() has the argument's dp as significant figures", {
  expect_identical(format(exp(sigfig(2.303, dp = 3))), "10.0")
  expect_identical(format(exp(sigfig(2.3, dp = 1))), "10")
  expect_identical(format(exp(sigfig(0.5, dp = 2))), "1.6")
  # At least 1 significant figure
  expect_identical(format(exp(sigfig(2.3, dp = 0))), "10")
  # 9.7e9 to 1 figure is 1e10
  expect_identical(get_dp(exp(sigfig(23, dp = -1))), -10L)
  expect_identical(get_dp(exp(sigfig(1200, dp = -2))), -2L)
  # expm1() is exp() less exact 1
  expect_identical(format(expm1(sigfig(0.5, dp = 2))), "0.6")
  expect_identical(get_dp(expm1(sigfig(1e-10, dp = 12))), 11L)
  expect_identical(exp(sigfig(0)), sigfig(1))
  # Inverse of log()
  expect_identical(format(exp(log(sigfig(2.5, 2)))), "2.5")
  expect_identical(format(10^log10(sigfig(1234, 4))), "1234")
})

test_that("value-dependent precision is run length encoded", {
  n <- 1000
  x <- sigfig(rep(1.5, n), dp = 1)
  expect_equal(state(x * 2), "compact")
  expect_equal(nrow(dp_runs(x * sigfig(2.0, 2))), 1L)
  expect_equal(state(x / 3), "compact")
  expect_equal(state(sqrt(x)), "compact")
  expect_equal(state(log(x)), "compact")
  expect_equal(state(exp(x)), "compact")
  expect_equal(state(x^2), "compact")
  expect_equal(state(cumprod(sigfig(rep(1, n), dp = 1))), "compact")
  y <- sigfig(rep(c(1.5, 150), each = n / 2), 2) * sigfig(2, 2)
  expect_equal(dp_runs(y), data.frame(dp = c(1L, -1L), length = c(n / 2, n / 2)))
  expect_equal(dp_runs(sigfig(rep(1.5, n)) * 2), data.frame(dp = NA_integer_, length = n))
  # Incompressible results are ordinary integers
  set.seed(1)
  a <- runif(n, 1, 1000)
  z <- sigfig(a, dp = 2) * 2
  expect_equal(state(z), "ordinary")
  expect_identical(get_dp(z), ref_product_dp(sigfig(a, dp = 2), sigfig(2), a * 2))
  # Compressible after incompressible (and the reverse)
  b <- c(a, rep(1.5, 10 * n))
  expect_identical(
    get_dp(sigfig(b, dp = 2) * 2),
    ref_product_dp(sigfig(b, dp = 2), sigfig(2), b * 2)
  )
  expect_identical(
    get_dp(sigfig(rev(b), dp = 2) * 2),
    ref_product_dp(sigfig(rev(b), dp = 2), sigfig(2), rev(b) * 2)
  )
  expect_canonical(get_dp(sigfig(b, dp = 2) * 2))
})
