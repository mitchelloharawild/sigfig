test_that("+, - and %% round both operands to the coarsest decimal places first", {
  # 3.2 + 4.1
  z <- sigfig(3.2, dp = 1) + sigfig(4.12, dp = 2)
  expect_identical(z, sigfig(7.3, dp = 1))
  # 3.14 - 3.1 is 0.0, whatever the hidden digits of 3.1
  a <- sigfig(3.14, dp = 2)
  b <- sigfig(3.06, dp = 1)
  expect_identical(format(a - b), "0.0")
  expect_true(a == b)
  expect_true(a - b == 0)
  # Exact numbers are rounded too, as in comparisons
  expect_identical(a + 0.006, sigfig(3.15, dp = 2))

  x <- sigfig(c(7.25, 8), dp = c(2, NA))
  y <- sigfig(c(2.5, 3), dp = c(1, NA))
  for (op in c("+", "-", "%%")) {
    f <- match.fun(op)
    if (op == "%%") {
      # Remainders jump, so use each displayed value rather than rounding the
      # divisor to the common precision (which could make it zero)
      expect_identical(f(x, y), sigfig(c(7.25 %% 2.5, 2), dp = c(1, NA)))
      expect_identical(f(x, sigfig(2, dp = 0)), sigfig(c(1.25, 0), dp = 0))
      expect_identical(sigfig(1234, dp = 0) %% sigfig(0.37, dp = 2), sigfig(1234 %% 0.37, dp = 0))
      next
    }
    # 7.25 to 1 decimal place is 7.2 (to even)
    expect_identical(f(x, y), sigfig(f(c(7.2, 8), c(2.5, 3)), dp = c(1, NA)))
    expect_identical(f(x, 2), sigfig(f(c(7.25, 8), 2), dp = c(2, NA)))
    expect_identical(f(2, x), sigfig(f(2, c(7.25, 8)), dp = c(2, NA)))
    expect_identical(f(2L, x), f(2, x))
    expect_identical(f(x, 1:2), sigfig(f(c(7.25, 8), 1:2), dp = c(2, NA)))
    expect_identical(f(x, sigfig(2, dp = 0)), sigfig(f(c(7, 8), 2), dp = 0))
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
  # Multiplying by an exact zero is exactly zero
  expect_identical(zero * 0, sigfig(0))
  expect_identical(sigfig(0) * sigfig(2.5, 2), sigfig(0))
  expect_identical(sigfig(1234, 4) * 0, sigfig(0))
  expect_identical(0 / sigfig(1234, 4), sigfig(0))
  expect_identical(prod(sigfig(c(2.5, 0), dp = c(1, NA))), sigfig(0))
  expect_identical(get_dp(cumprod(sigfig(c(2.5, 0, 3.1), dp = c(1, NA, 1)))), c(1L, NA, NA))
  # Dividing a zero
  expect_identical(get_dp(zero / 15), 2L)
  expect_identical(get_dp(zero / 1000), 4L)
  expect_identical(format(zero / 1000), "0.0000")
  expect_identical(get_dp(zero / sigfig(0.25, 2)), 0L)
  # Dividing by a zero: not finite, with the coarsest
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
  # Of the displayed values: 1200 %/% 7
  expect_identical(sigfig(1234, dp = -2) %/% 7, sigfig(171, dp = -1))
  expect_identical(format(sigfig(1234, dp = -2) %/% 7), "170")
  expect_identical(sigfig(0.04, dp = 1) %/% 0.001, sigfig(0, dp = -2))
  expect_identical(sigfig(2.96, dp = 1) %/% 1, sigfig(3, dp = 0))
  expect_identical(sigfig(2.96, dp = 1) %% 3, sigfig(0, dp = 1))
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
  # Exactly 1 or 0
  expect_identical(sigfig(3.2, dp = 1)^0, sigfig(1))
  expect_identical(1^sigfig(3.2, dp = 1), sigfig(1))
  expect_identical(0^sigfig(3.2, dp = 1), sigfig(0))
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
  expect_error(x + sigfig(), class = "sigfig_error_size")
  expect_length(sigfig(1) + sigfig(), 0)
  expect_length(sigfig() + 1, 0)
  expect_error(x + 1:2, class = "sigfig_error_size")
  expect_identical(x + c(a = 1), sigfig(2:4, dp = 1))
})

test_that("unsupported", {
  x <- sigfig(1, dp = 1)
  expect_error(x + "a", class = "sigfig_error_op")
  expect_error("a" + x, class = "sigfig_error_op")
  expect_error(x + TRUE, class = "sigfig_error_op")
  expect_error(x & x, class = "sigfig_error_op")
  expect_error(!x, class = "sigfig_error_op")
  expect_error(x + list(1), class = "sigfig_error_op")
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
  # The smallest or largest element, with its precision
  expect_identical(min(x), sigfig(1.25, dp = 2))
  expect_identical(max(x), sigfig(4))
  expect_identical(range(x), sigfig(c(1.25, 4), dp = c(2, NA)))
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

test_that("min() and max() are pmin() and pmax() of all elements", {
  # Not a coarse 0 from 100 (to the nearest ten)
  s <- sigfig(c(1.234, 100), dp = c(3, -1))
  expect_identical(min(s), sigfig(1.234, dp = 3))
  expect_identical(min(s), pmin(s[1], s[2]))
  expect_identical(max(s), pmax(s[1], s[2]))
  expect_identical(min(s, sigfig(0.5, dp = 1)), sigfig(0.5, dp = 1))
  set.seed(5)
  x <- sigfig(round(runif(300, 0, 10), 2), dp = sample(c(-1:3, NA), 300, TRUE))
  expect_identical(min(x), Reduce(pmin, as.list(x)))
  expect_identical(max(x), Reduce(pmax, as.list(x)))
  accumulate <- function(f, x) {
    out <- as.list(x)
    for (k in seq_along(out)[-1]) out[[k]] <- f(out[[k - 1]], out[[k]])
    do.call(c, out)
  }
  expect_identical(cummin(x), accumulate(pmin, x))
  expect_identical(cummax(x), accumulate(pmax, x))
  # Each element of pmin() has its own precision
  expect_identical(pmin(s, rev(s)), s[c(1, 1)])
  expect_identical(pmin(0, s), sigfig(c(0, 0)))
  expect_identical(pmax(s, sigfig(50, dp = 0)), sigfig(c(50, 100), dp = c(0, -1)))
  expect_error(pmin(s, sigfig(1:3)), class = "sigfig_error_size")
  # Without sigfig vectors, base R's
  expect_identical(pmin(c(1, 5), 3), c(1, 3))
  expect_identical(pmax(c(a = 1, b = 5), 3, na.rm = TRUE), c(a = 3, b = 5))
  # Equal displayed values keep the first, as pmin() does
  e <- sigfig(c(3.14, 3.06), dp = c(2, 1))
  expect_identical(min(e), e[1])
  expect_identical(pmin(e[1], e[2]), e[1])
  expect_identical(min(rev(e)), e[2])
  # Missing values
  y <- sigfig(c(2.5, NA, 1.25), dp = c(1, 2, 2))
  expect_identical(min(y), sigfig(NA))
  expect_identical(min(y, na.rm = TRUE), sigfig(1.25, dp = 2))
  expect_identical(cummin(y), sigfig(c(2.5, NA, NA), dp = c(1, NA, NA)))
  expect_identical(pmin(y[1:2], y[c(3, 3)]), sigfig(c(1.25, NA), dp = c(2, NA)))
  expect_warning(m <- max(sigfig()), "-Inf")
  expect_identical(m, sigfig(-Inf))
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
  # The extreme so far, with its precision
  expect_identical(cummin(x), sigfig(c(3, 1.25, 1.25, 1.25), dp = c(NA, 2, 2, 2)))
  expect_identical(cummax(x), sigfig(c(3, 3, 3, 4), dp = c(NA, NA, NA, 3)))
})

test_that("math", {
  x <- sigfig(c(4, -2.75, 1234), dp = c(1, NA, -2))
  expect_identical(abs(x), sigfig(c(4, 2.75, 1234), dp = c(1, NA, -2)))
  expect_identical(sqrt(x[1]), sigfig(2, dp = 1))
  expect_identical(sign(x), sigfig(c(1, -1, 1)))
  # Of the displayed values
  # Exact numbers become known to the units, as with round()
  expect_identical(floor(x), sigfig(c(4, -3, 1200), dp = c(0, 0, -2)))
  expect_identical(ceiling(x), sigfig(c(4, -2, 1200), dp = c(0, 0, -2)))
  expect_identical(trunc(x), sigfig(c(4, -2, 1200), dp = c(0, 0, -2)))
  expect_identical(get_dp(round(sigfig(pi), 2)), 2L)
  y <- sigfig(c(2.96, 3.04, -0.04), dp = 1)
  expect_identical(floor(y), sigfig(c(3, 3, 0), dp = 0))
  expect_identical(ceiling(y), sigfig(c(3, 3, 0), dp = 0))
  expect_true(all(floor(y[1:2]) == y[1:2]))
  expect_identical(sign(y), sigfig(c(1, 1, 0)))
  expect_identical(as.integer(y), c(3L, 3L, 0L))
  expect_identical(is.finite(x / 0), rep(FALSE, 3))
  expect_identical(is.infinite(x / 0), rep(TRUE, 3))
  expect_identical(is.nan(sigfig(c(NaN, NA), dp = 1)), c(TRUE, FALSE))
})

test_that("rounding", {
  x <- sigfig(c(1234.567, 1.5, 1234), dp = c(3, NA, -2))
  expect_identical(round(x), sigfig(c(1235, 2, 1200), dp = c(0, 0, -2)))
  expect_identical(round(x, 1), sigfig(c(1234.6, 1.5, 1200), dp = c(1, 1, -2)))
  # The displayed value is rounded: 2.5 (hiding 2.54) to even
  expect_identical(round(sigfig(2.54, dp = 1)), sigfig(2, dp = 0))
  expect_identical(round(x, c(2, 0, -3)), sigfig(c(1234.57, 2, 1000), dp = c(2, 0, -3)))
  expect_identical(signif(sigfig(c(9.96, 0, 1234.567), dp = 3), 2), sigfig(c(10, 0, 1200), dp = c(0, 3, -2)))
  expect_error(round(x, 1:2), class = "sigfig_error_size")
  expect_error(round(x, NA), "missing")
  expect_length(round(sigfig()), 0)
})

test_that("values match base arithmetic", {
  set.seed(4)
  a <- c(runif(100, -1e3, 1e3), NA, NaN, Inf, -Inf, 0, -0, 1e308, 5e-324)
  b <- c(rev(a)[-1], 3)
  x <- sigfig(a, dp = 2)
  y <- sigfig(b)
  # +, - and %% use both operands to the common dp (2)
  r <- function(v) sigfig_round(v, 2L)
  for (op in c("+", "-")) {
    f <- function(e1, e2) suppressWarnings(match.fun(op)(e1, e2))
    expect_identical(as.double(f(x, y)), f(r(a), r(b)))
    expect_identical(as.double(f(x, 2.5)), f(r(a), 2.5))
    expect_identical(as.double(f(-1.5, x)), f(-1.5, r(a)))
    expect_identical(as.double(f(x[1], y)), f(r(a[1]), r(b)))
  }
  # %% and %/% jump, so use the displayed values
  f <- function(e1, e2) suppressWarnings(e1 %% e2)
  expect_identical(as.double(f(x, y)), f(r(a), b))
  expect_identical(as.double(f(-1.5, x)), f(-1.5, r(a)))
  f <- function(e1, e2) suppressWarnings(e1 %/% e2)
  expect_identical(as.double(f(x, y)), f(r(a), b))
  expect_identical(as.double(f(-1.5, x)), f(-1.5, r(a)))
  # *, / and ^ use full values, except where the full or displayed values give
  # a result which isn't finite, or an operand displays as zero
  ref <- function(f, a, da, b, db) {
    full <- f(a, b)
    shown <- f(da, db)
    use <- (!is.finite(full) | da == 0 | db == 0) & (!is.finite(full) | !is.finite(shown))
    use[is.na(use)] <- TRUE
    ifelse(use, shown, full)
  }
  for (op in c("*", "/", "^")) {
    f <- function(e1, e2) suppressWarnings(match.fun(op)(e1, e2))
    expect_identical(as.double(f(x, y)), ref(f, a, r(a), b, b))
    expect_identical(as.double(f(x, 2.5)), ref(f, a, r(a), 2.5, 2.5))
    expect_identical(as.double(f(-1.5, x)), ref(f, -1.5, -1.5, a, r(a)))
    expect_identical(as.double(f(x[1], y)), ref(f, a[1], r(a[1]), b, b))
    # Away from those, the full values
    ok <- is.finite(f(a, b)) & r(a) != 0 & b != 0
    expect_identical(as.double(f(x, y))[ok], f(a, b)[ok])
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

# Common functions -------------------------------------------------------------

test_that("weighted.mean() has the coarsest dp of the elements used", {
  x <- sigfig(c(3.14159, 1.5, 22.25, 1.5), dp = c(2, 1, 0, 1))
  out <- weighted.mean(x, c(1, 2, 3, 4))
  # Of the displayed values
  shown <- c(3.14, 1.5, 22, 1.5)
  expect_identical(out, sigfig(weighted.mean(shown, 1:4), dp = 0))
  # Elements with no weight aren't used
  out <- weighted.mean(x, c(1, 2, 0, 4))
  expect_identical(get_dp(out), 1L)
  expect_equal(as.double(out), weighted.mean(shown, c(1, 2, 0, 4)))
  # Weights may be sigfig vectors, and are exact
  expect_identical(
    weighted.mean(x, sigfig(c(1, 2, 0, 4), dp = 0)), out
  )
  # Missing values
  y <- c(x, sigfig(NA, dp = -1))
  w <- c(1, 2, 3, 4, 5)
  expect_true(is.na(weighted.mean(y, w)))
  expect_identical(
    weighted.mean(y, w, na.rm = TRUE),
    weighted.mean(x, w[1:4])
  )
  expect_identical(weighted.mean(x), mean(x))
  expect_error(weighted.mean(x, 1:2), "same size")
  expect_identical(get_dp(weighted.mean(sigfig(1:2), c(1, 1))), NA_integer_)
})

test_that("diff() uses the subtraction rule", {
  x <- sigfig(c(3.14159, 1.5, 22.25, 1.5), dp = c(2, 1, 0, 1))
  expect_identical(get_dp(diff(x)), c(1L, 0L, 0L))
  expect_identical(get_dp(diff(x, lag = 2)), c(0L, 1L))
  expect_identical(get_dp(diff(x, differences = 2)), c(0L, 0L))
  # 22 - 3 and 1.5 - 1.5, each pair at its coarsest dp
  expect_equal(as.double(diff(x, 2)), c(19, 0))
  expect_identical(diff(x[1]), x[0])
})

test_that("seq() has the coarsest dp of the arguments determining it", {
  s <- seq(sigfig(1, dp = 1), by = 0.5, length.out = 3)
  expect_identical(s, sigfig(c(1, 1.5, 2), dp = 1))
  expect_identical(
    seq(sigfig(1, dp = 2), 3, by = sigfig(0.5, dp = 1)),
    sigfig(c(1, 1.5, 2, 2.5, 3), dp = 1)
  )
  # `to` is only a bound when `by` is given or without a size
  expect_identical(
    seq(sigfig(1, dp = 2), sigfig(3, dp = 0)),
    sigfig(1:3, dp = 2)
  )
  expect_identical(
    seq(sigfig(1, dp = 2), sigfig(3, dp = 0), length.out = 3),
    sigfig(c(1, 2, 3), dp = 0)
  )
  expect_identical(
    seq(sigfig(3, dp = 2), by = sigfig(-1, dp = 1), length.out = 2),
    sigfig(c(3, 2), dp = 1)
  )
  expect_identical(get_dp(seq(sigfig(1, dp = 2), along.with = 1:4)), rep(2L, 4))
})

test_that("all.equal() compares values and decimal places", {
  x <- sigfig(c(3.14159, 1.5), dp = c(2, 1))
  expect_true(all.equal(x, x))
  expect_true(isTRUE(all.equal(x, sigfig(c(3.14159, 1.5), dp = c(2, 1)))))
  expect_match(all.equal(x, set_dp(x, 1)), "Decimal places differ in 1 element")
  expect_true(all.equal(x, set_dp(x, 1), check.dp = FALSE))
  expect_match(all.equal(x, x + 1), "Mean relative difference")
  expect_true(all.equal(x, sigfig(as.double(x) + 1e-10, dp = c(2, 1))))
  expect_match(all.equal(x, as.double(x)), "exact")
  expect_true(all.equal(x, as.double(x), check.dp = FALSE))
  expect_match(all.equal(x, x[1]), "Lengths")
  expect_match(all.equal(x, "a"), "current is character")
  expect_true(all.equal(sigfig(NA, dp = 1), sigfig(NA, dp = 1)))
  expect_match(all.equal(sigfig(1), sigfig(1, dp = 1)), "differ")
})

test_that("common base functions keep or ignore precision", {
  x <- sigfig(c(3.14159, 1.5, 22.25, 1.5), dp = c(2, 1, 0, 1))
  expect_identical(rev(x), x[4:1])
  expect_identical(sort(x), x[c(2, 4, 1, 3)])
  expect_identical(sort(x, decreasing = TRUE), x[c(3, 1, 2, 4)])
  expect_identical(order(x), c(2L, 4L, 1L, 3L))
  expect_identical(rank(x), c(3, 1.5, 4, 1.5))
  expect_identical(unique(x), x[1:3])
  expect_identical(duplicated(x), c(FALSE, FALSE, FALSE, TRUE))
  expect_identical(xtfrm(x), c(2L, 1L, 3L, 1L))
  expect_identical(seq_along(x), 1:4)
  expect_identical(rep(x[1:2], 2), x[c(1, 2, 1, 2)])
  expect_identical(head(x, 2), x[1:2])
  expect_identical(tail(x, 2), x[3:4])
  expect_identical(split(x, c(1, 1, 2, 2)), list(`1` = x[1:2], `2` = x[3:4]))
  expect_identical(as.list(x), list(x[1], x[2], x[3], x[4]))
  expect_identical(toString(x), "3.14, 1.5, 22, 1.5")
  expect_identical(as.data.frame(x)$x, x)
  expect_identical(
    cut(x, c(0, 2, 30)),
    cut(as.double(x), c(0, 2, 30))
  )
  expect_identical(get_dp(range(x)), c(1L, 0L))
  expect_identical(get_dp(cumsum(x)), c(2L, 1L, 0L, 0L))
  expect_identical(get_dp(cummin(x)), c(2L, 1L, 1L, 1L))
  expect_identical(get_dp(cummax(x)), c(2L, 2L, 0L, 0L))
  expect_identical(get_dp(cumprod(x)), c(2L, 1L, -1L, -1L))
  # scale() is a plain matrix
  expect_false(is_sigfig(scale(x)))
  expect_equal(dim(scale(x)), c(4L, 1L))
  # pmin()/pmax() give an element of an argument with its precision
  expect_identical(pmin(x, 2)[2], sigfig(1.5, dp = 1))
  expect_identical(pmax(x, 2)[1], sigfig(3.14159, dp = 2))
  expect_identical(pmax(x, 2)[2], sigfig(2))
  # ifelse() isn't generic, giving plain numbers
  expect_identical(ifelse(x > 2, x, 0), c(3.14159, 0, 22.25, 0))
})

test_that("summary() uses the coarsest dp, also in data frames", {
  x <- sigfig(c(1.25, 2.5, 4.125, NA), dp = c(2, 1, 3, 1))
  s <- summary(x)
  expect_identical(
    unname(unclass(s)[1:6]),
    format(sigfig(c(1.25, 1.875, 2.5, 2.625, 3.3125, 4.125), dp = 1))
  )
  expect_identical(unname(s[["NA's"]]), "1")
  df <- summary(data.frame(x = x))
  expect_match(df[1, 1], "Min\\.   :1\\.")
  expect_match(df[7, 1], "NA's   :1")
})

test_that("non-generic stats functions give plain numbers", {
  x <- sigfig(c(3.14159, 1.5, 22.25, 1.5), dp = c(2, 1, 0, 1))
  v <- as.double(x)
  expect_identical(var(x), var(v))
  expect_identical(sd(x), sd(v))
  expect_identical(IQR(x), IQR(v))
  expect_identical(cor(x, rev(x)), cor(v, rev(v)))
  expect_false(is_sigfig(var(x)))
  expect_false(is_sigfig(sd(x)))
  expect_false(is_sigfig(IQR(x)))
  expect_false(is_sigfig(cor(x, rev(x))))
  # mad() is built from median() and -, so keeps a precision, with deviations
  # from displayed values at their coarsest dp
  expect_true(is_sigfig(mad(x)))
  expect_equal(as.double(mad(x)), 1.4826 * as.double(median(abs(x - median(x)))))
  expect_identical(
    sigfig(sd(x), dp = min(get_dp(x), na.rm = TRUE)),
    sigfig(sd(v), dp = 0)
  )
})

test_that("long vectors and lists print", {
  op <- options(max.print = 5)
  on.exit(options(op))
  expect_output(print(sigfig(1:20, dp = 0)), "omitted 15 entries")
  expect_output(print(list(a = sigfig(1.5, dp = 1))), "1.5")
  expect_output(str(list(a = sigfig(1.5, dp = 1))), "sigfig")
})

test_that("displayed values decide at singularities and domain edges", {
  # Each displays as a point where the function is undefined or infinite
  expect_identical(log(sigfig(0.04, dp = 1)), sigfig(-Inf, dp = 1))
  expect_identical(log10(sigfig(0.4, dp = 0)), sigfig(-Inf, dp = 0))
  expect_identical(sqrt(sigfig(-0.04, dp = 1)), sigfig(0, dp = 1))
  expect_identical(log(sigfig(-0.04, dp = 1)), sigfig(-Inf, dp = 1))
  expect_identical(format(asin(sigfig(1.04, dp = 1))), "1.6")
  expect_identical(format(acosh(sigfig(0.96, dp = 1))), "0.0")
  expect_identical(atanh(sigfig(0.996, dp = 2)), sigfig(Inf, dp = 2))
  expect_identical(log1p(sigfig(-1.04, dp = 1)), sigfig(-Inf, dp = 1))
  expect_warning(g <- gamma(sigfig(0.04, dp = 1)), "NaN")
  expect_true(is.nan(g))
  expect_identical(as.double(sigfig(-2, dp = 1)^sigfig(2.04, dp = 1)), 4)
  expect_true(is.nan(sigfig(Inf, dp = 1) * sigfig(0.04, dp = 1)))
  # Elsewhere the full values, without warnings for replaced results
  expect_no_warning(sqrt(sigfig(c(-0.04, 4), dp = 1)))
  expect_equal(as.double(log(sigfig(c(0.06, 1.04), dp = 1))), log(c(0.06, 1.04)))
  expect_equal(as.double(asin(sigfig(0.96, dp = 1))), asin(0.96))
  expect_warning(sqrt(sigfig(-1, dp = 1)), "NaN")
  # Exact values are as they are, including negative zero
  expect_identical(1 / sigfig(-0), sigfig(-Inf))
  expect_identical(log(sigfig(1e-300)), sigfig(log(1e-300)))
  # cut() of the displayed values
  expect_identical(cut(sigfig(c(1.04, 2.96), dp = 1), c(0, 1, 3)), cut(c(1, 3), c(0, 1, 3)))
})

test_that("a value displayed as zero is zero when dividing by it", {
  zero <- sigfig(0.04, dp = 1)
  expect_identical(sigfig(2, dp = 1) / zero, sigfig(Inf, dp = 1))
  expect_identical(sigfig(-2, dp = 2) / zero, sigfig(-Inf, dp = 1))
  expect_identical(sigfig(0, dp = 1) / zero, sigfig(NaN, dp = 1))
  # A numerator displayed as zero is zero too, whatever its hidden value
  expect_identical(zero / zero, sigfig(NaN, dp = 1))
  expect_identical(sigfig(-0.01, dp = 1) / zero, sigfig(NaN, dp = 1))
  expect_identical(2 / zero, sigfig(Inf, dp = 1))
  expect_identical(sigfig(2, dp = 1) %/% zero, sigfig(Inf, dp = 0))
  expect_identical(sigfig(2, dp = 1) %% zero, sigfig(NaN, dp = 1))
  # Elementwise and recycled, with other divisors unaffected
  y <- sigfig(c(0.04, 0.5, -0.02, 0), dp = c(1, 1, 1, 1))
  expect_equal(as.double(sigfig(1, dp = 2) / y), c(Inf, 2, Inf, Inf))
  expect_equal(as.double(sigfig(c(1, 2, 3, 4), dp = 2) / y), c(Inf, 4, Inf, Inf))
  expect_equal(as.double(sigfig(c(1, 2, 3, 4), dp = 2) %% y), c(NaN, 0, NaN, NaN))
  # Exact divisors, including exact zero, are unaffected
  expect_identical(sigfig(2, dp = 1) / 0.04, sigfig(50, dp = 0))
  expect_identical(sigfig(2, dp = 1) / sigfig(0.04), sigfig(50, dp = 0))
  # Without a zero divisor, a numerator displayed as zero keeps its value
  expect_equal(as.double(zero * 100), 4)
  expect_equal(as.double(zero / 2), 0.02)
  # A base displaying as zero with a negative exponent
  expect_identical(zero^-1, sigfig(Inf, dp = 1))
  expect_equal(as.double(zero^c(-1, 2)), c(Inf, 0.0016))
  expect_equal(as.double(y^-1), c(Inf, 2, Inf, Inf))
  expect_equal(as.double(zero^2), 0.0016)
})
