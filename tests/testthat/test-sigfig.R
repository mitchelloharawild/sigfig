test_that("constructs from decimal places", {
  x <- sigfig(c(1.25, 2), dp = c(2, 0))
  expect_s3_class(x, "sigfig", exact = TRUE)
  expect_true(is_sigfig(x))
  expect_false(is_sigfig(1))
  expect_true(is.numeric(x))
  expect_true(is.double(x))
  expect_identical(typeof(x), "double")
  expect_identical(as.double(x), c(1.25, 2))
  expect_identical(get_dp(x), c(2L, 0L))
  expect_identical(attr(x, "dp"), c(2L, 0L))
  expect_length(sigfig(), 0)
  expect_identical(get_dp(sigfig(1:3)), rep(NA_integer_, 3))
  expect_identical(as.double(sigfig(1, dp = 1:2)), c(1, 1))
  expect_identical(sigfig(c(a = 1), dp = c(b = 1)), sigfig(1, dp = 1))
  expect_null(names(sigfig(c(a = 1))))
  expect_error(sigfig(1:2, dp = 1:3), class = "sigfig_error_size")
  expect_error(sigfig("a"), class = "sigfig_error_type")
  expect_error(sigfig(1, dp = 1.5), class = "sigfig_error_lossy")
  expect_error(sigfig(1, dp = 1101), "between")
  expect_error(sigfig(matrix(1:4, 2)), "dimensions")
  expect_error(sigfig(1, sf = 2, dp = 1), "at most one")
  expect_error(new_sigfig(1L, 1L), "double")
  expect_error(new_sigfig(c(a = 1), 1L), "attributes")
  expect_error(new_sigfig(1, 1), "integer")
  expect_error(new_sigfig(1, 1:2), "same size")
  expect_identical(new_sigfig(1, c(a = 2L)), sigfig(1, dp = 2))
  expect_error(get_dp(1), "sigfig")
})

test_that("constructs from significant figures", {
  x <- sigfig(c(3.14159, 0.996, 1234.5, 0.00123, 0, -9.96, 1e-300), 2)
  expect_identical(get_dp(x), c(1L, 1L, -2L, 4L, 1L, 0L, 301L))
  expect_identical(format(x), c("3.1", "1.0", "1200", "0.0012", "0.0", "-10", paste0("0.", strrep("0", 299), "10")))
  expect_identical(sigfig(3.14159, 3), sigfig(3.14159, sf = 3))
  expect_identical(format(sigfig(3.14159, 3)), "3.14")
  expect_identical(get_dp(sigfig(c(1, 1234), c(1, 2))), c(0L, -2L))
  expect_identical(get_dp(sigfig(c(1, NA, NaN, Inf, -Inf, 5), c(1, 1, 1, 1, 1, NA))), c(0L, rep(NA_integer_, 5)))
  expect_identical(get_dp(sigfig(0, 1)), 0L)
  expect_identical(get_dp(sigfig(.Machine$double.xmax, 1)), -308L)
  expect_identical(get_dp(sigfig(c(1.5, 1.5), dp = NULL)), c(NA_integer_, NA_integer_))
  expect_error(sigfig(1, 0), "at least 1")
  expect_error(sigfig(1, -1), "at least 1")
  expect_error(sigfig(1, 1.5), class = "sigfig_error_lossy")
  expect_error(sigfig(1:2, 1:3), class = "sigfig_error_size")
  expect_error(sigfig(5e-324, 1000), "decimal places")
  expect_error(sigfig(1, "a"), class = "sigfig_error_type")
  # Long vectors with a single sf stay compact where magnitudes repeat
  expect_equal(state(sigfig(rep(c(1.5, 150), each = 100), 2)), "compact")
})

test_that("accessors", {
  x <- sigfig(1:200, dp = rep(1:2, each = 100))
  expect_equal(dp_runs(x), data.frame(dp = 1:2, length = c(100L, 100L)))
  expect_equal(dp_runs(sigfig(1:3, dp = c(1, 2, 1)))$dp, c(1L, 2L, 1L))
  expect_identical(nrow(dp_runs(sigfig())), 0L)
  expect_identical(get_dp(set_dp(x, 5))[200], 5L)
  expect_identical(format(set_dp(sigfig(1.256, dp = 1), 2)), "1.26")
  expect_error(set_dp(x, 1:3), "size 1 or 200")
  expect_error(set_dp(1, 1), "sigfig")
  p <- get_dp(x)
  p[1] <- 9L
  expect_identical(get_dp(x)[1], 1L)

  y <- sigfig(c(3.14159, 0.996, 1234, 0.04, 0, 5000, -12.5, NA, Inf, 2),
              dp = c(2, 2, -2, 1, 2, -4, 0, 1, 1, NA))
  # Zeros have dp + 1 (at least 1), as sigfig(0, sf) has sf - 1 dp
  expect_identical(get_sf(y), c(3L, 3L, 2L, 2L, 3L, 1L, 2L, NA, NA, NA))
  zeros <- sigfig(0, dp = c(0, 1, 3, -2))
  expect_identical(get_sf(zeros), c(1L, 2L, 4L, 1L))
  expect_identical(set_sf(zeros[1:3], get_sf(zeros[1:3])), zeros[1:3])
  expect_identical(get_sf(sigfig(0, 1:3)), 1:3)
  expect_identical(get_sf(sigfig()), integer())
  z <- set_sf(y, 2)
  expect_identical(as.double(z), as.double(y))
  expect_identical(get_dp(z), c(1L, 1L, -2L, 3L, 1L, -2L, 0L, NA, NA, 1L))
  expect_identical(get_sf(set_sf(y[1:3], 1:3)), 1:3)
  expect_identical(get_sf(sigfig(c(1.04, 123.456, 0.00999), 3)), c(3L, 3L, 3L))
  expect_error(set_sf(y, 1:2), "size 1 or 10")
  expect_error(set_sf(y, 0), "at least 1")
  expect_error(get_sf(1), "sigfig")
})

test_that("plain integer dp is accepted and recompressed", {
  n <- 200
  x <- structure(as.double(1:n), dp = rep(1:2, each = n / 2), class = "sigfig")
  expect_equal(state(x), "ordinary")
  expect_identical(get_dp(x), rep(1:2, each = n / 2))
  expect_identical(format(x[1:2]), c("1.0", "2.0"))
  expect_equal(state(x[1:100]), "compact")
  expect_equal(state(x + 1), "compact")
  expect_equal(state(set_dp(x, get_dp(x))), "compact")
  expect_identical(as_sigfig(x), x)
  # A missing dp is exact
  y <- structure(c(1.25, 2), class = "sigfig")
  expect_identical(get_dp(y), c(NA_integer_, NA_integer_))
  expect_identical(format(y), c("1.25", "2"))
  # Double dp from other software
  z <- structure(c(1.25, 2), dp = c(1, 0), class = "sigfig")
  expect_identical(get_dp(z), c(1L, 0L))
  # Stale or mismatched attributes
  bad <- structure(c(1.25, 2, 3), dp = 1:2, class = "sigfig")
  expect_error(get_dp(bad), "same size")
  expect_error(format(bad), "It has size 2, not 3")
  expect_error(as_sigfig(bad), "same size")
  expect_error(get_dp(structure(1, dp = 1.5, class = "sigfig")),
               class = "sigfig_error_lossy")
})

test_that("serialises as plain numbers", {
  x <- sigfig(1:1e5 / 8, dp = rep(c(1L, -1L), each = 5e4))
  y <- unserialize(serialize(x, NULL))
  expect_identical(format(y), format(x))
  expect_identical(get_dp(y), get_dp(x))
  # Plain integer, so readable without sigfig
  expect_equal(state(y), "ordinary")
  expect_equal(state(y + 1), "compact")
  expect_equal(state(y[1:1000]), "compact")
  # Runs compress well with gzip
  rds <- tempfile(fileext = ".rds")
  on.exit(unlink(rds))
  saveRDS(x, rds)
  saveRDS(as.double(x), rds2 <- tempfile(fileext = ".rds"))
  on.exit(unlink(rds2), add = TRUE)
  expect_lt(file.size(rds) - file.size(rds2), 2000)
  expect_identical(readRDS(rds), y)
})

test_that("base R can read saved vectors without sigfig", {
  skip_on_cran()
  rds <- tempfile(fileext = ".rds")
  script <- tempfile(fileext = ".R")
  on.exit(unlink(c(rds, script)))
  saveRDS(sigfig(c(1.25, 2.5, 1234), dp = c(1, 1, -2)), rds)
  # sigfig is neither attached nor loaded, nor on the library path
  writeLines(c(
    # vctrs is loaded by most tidyverse sessions, and mustn't take over
    "if (requireNamespace('vctrs', quietly = TRUE)) invisible(loadNamespace('vctrs'))",
    sprintf("x <- readRDS(%s)", deparse(rds)),
    "stopifnot(!'sigfig' %in% loadedNamespaces())",
    "stopifnot(is.numeric(x), is.double(x), length(x) == 3)",
    "stopifnot(identical(as.double(x), c(1.25, 2.5, 1234)))",
    "stopifnot(identical(attr(x, 'dp'), c(1L, 1L, -2L)))",
    "stopifnot(identical(sum(x), 1237.75), identical(x[[2]] * 2, 5))",
    "stopifnot(!'sigfig' %in% loadedNamespaces())",
    "stopifnot(mean(x) == 1237.75 / 3, round(x)[1] == 1)",
    "stopifnot(identical(as.double(x + 1), c(2.25, 3.5, 1235)), identical(x == 2.5, c(FALSE, TRUE, FALSE)))",
    "stopifnot(identical(as.numeric(x), c(1.25, 2.5, 1234)), identical(-as.double(x), c(-1.25, -2.5, -1234)))",
    "cat(class(x), sep = ',')"
  ), script)
  out <- system2(
    file.path(R.home("bin"), "Rscript"), c("--vanilla", script),
    stdout = TRUE
  )
  expect_identical(out, "sigfig")
})

test_that("1e6 elements stay compact", {
  skip_if_not_installed("vctrs")
  n <- 1e6
  x <- sigfig(as.double(seq_len(n)), dp = rep(1:2, each = n / 2))
  runs <- function(x) nrow(dp_runs(x))
  for (y in list(
    x, x + 1, 1 - x, -x, round(x, 1),
    floor(x), cumsum(x), x[-1], x[seq(1, n, 2)], rev(x), rep(x, 2), c(x, x),
    x[x > 10], set_dp(x, 3), vctrs::vec_assign(x, 5, sigfig(1, dp = 9)),
    vctrs::vec_rbind(data.frame(x = x), data.frame(x = x))$x,
    vctrs::vec_slice(x, -1), vctrs::vec_c(x, x), vctrs::vec_rep(x, 2),
    x[order(-as.double(x))], sort(x), unique(x), x[!is.na(x)]
  )) {
    expect_equal(state(y), "compact")
    expect_lte(runs(y), 4)
  }
  # Significant figures give a run for each power of ten
  for (y in list(x * x, x / sigfig(3, dp = 1), exp(x / n), sqrt(x))) {
    expect_equal(state(y), "compact")
    expect_lte(runs(y), 16)
  }
  # Without materialising the source
  sum(x); range(x); x == 1; invisible(format(x[1:10])); vctrs::vec_unique(x[1:1000])
  invisible(vctrs::vec_chop(x, indices = list(1:10, 11:20)))
  invisible(sort(x)); is.na(x); head(x); vctrs::vec_group_id(x)
  expect_equal(state(x), "compact")

  # Actual memory, as object.size() assumes that dp is expanded
  gc()
  before <- gc()[2, 2]
  y <- x + x
  z <- y[seq_len(n - 1)]
  extra <- gc()[2, 2] - before
  expect_lt(extra, 17) # 8 MB each for values, with no dp (4 MB each)
})

test_that("dp which doesn't compress", {
  x <- sigfig(runif(1000), dp = rep_len(1:3, 1000))
  expect_equal(state(x), "ordinary")
  expect_equal(get_dp(x + x), rep_len(1:3, 1000))
  expect_equal(state(x + sigfig(1, dp = 0)), "compact")
  expect_equal(state(x[seq(1, 1000, 3)]), "compact")
  expect_equal(state(x[1:3]), "ordinary")
})

test_that("modification doesn't affect copies", {
  x <- sigfig(1:100, dp = 1)
  y <- x + 1
  z <- x
  z[2] <- sigfig(5.123, dp = 3)
  z[[3]] <- 1
  expect_identical(format(z[1:4]), c("1.0", "5.123", "1", "4.0"))
  expect_identical(format(x[1:4]), c("1.0", "2.0", "3.0", "4.0"))
  expect_identical(format(y[2]), "3.0")
  expect_equal(nrow(dp_runs(z)), 4)
  z <- set_dp(z, rep(0L, 100))
  expect_identical(format(z[1:2]), c("1", "5"))
  expect_identical(format(x[1:2]), c("1.0", "2.0"))
})

test_that("vctrs tools", {
  skip_if_not_installed("vctrs")
  x <- sigfig(c(1.5, NA, 2.25, NA), dp = c(1, 2, 2, NA))
  expect_identical(vctrs::vec_slice(x, 3), sigfig(2.25, dp = 2))
  expect_identical(vctrs::vec_c(x[1], 2, 3L, NA), sigfig(c(1.5, 2, 3, NA), dp = c(1, NA, NA, NA)))
  expect_identical(vctrs::vec_c(1, x[1]), sigfig(c(1, 1.5), dp = c(NA, 1)))
  expect_identical(c(x[1], x[3]), x[c(1, 3)])
  expect_identical(vctrs::vec_init(x, 2), sigfig(c(NA, NA)))
  expect_identical(is.na(x), c(FALSE, TRUE, FALSE, TRUE))
  expect_true(anyNA(x))
  expect_identical(vctrs::vec_detect_missing(x), is.na(x))
  # Unknown precision isn't missing
  expect_true(vctrs::vec_detect_complete(sigfig(1)))
  expect_identical(vctrs::vec_unique_count(x), 3L)
  expect_identical(x[c(1, NA)], sigfig(c(1.5, NA), dp = c(1, NA)))
  expect_identical(x[-(1:4)], sigfig())
  expect_identical(rep(x[1], 3), sigfig(rep(1.5, 3), dp = 1))
  expect_length(x, 4)
  expect_length(as.list(x), 4)
  expect_identical(x[[3]], sigfig(2.25, dp = 2))
  expect_error(x[[5]], class = "sigfig_error_subscript")
  expect_identical(vctrs::vec_ptype(x), sigfig())
  expect_identical(vctrs::vec_data(x), data.frame(value = as.double(x), dp = get_dp(x)))
  expect_identical(unclass(vctrs::vec_ptype_abbr(x)), "sigfig")
  expect_identical(vctrs::vec_ptype_full(x), "sigfig")
  is.na(x) <- 1
  expect_true(is.na(x[1]))
})

test_that("unique, sort and match use rounded value and dp", {
  skip_if_not_installed("vctrs")
  x <- sigfig(c(3.1, 3.1, 3.12, NA, NA, -0.04, 0.04), dp = c(1, 2, 1, 1, 2, 1, 1))
  expect_identical(format(unique(x)), c("3.1", "3.10", "NA", "0.0"))
  expect_identical(duplicated(x), c(FALSE, FALSE, TRUE, FALSE, TRUE, FALSE, TRUE))
  y <- sigfig(c(2, 3.14, 3.1, 1), dp = c(1, 2, 1, NA))
  expect_identical(format(sort(y)), c("1", "2.0", "3.1", "3.14"))
  expect_identical(order(sigfig(c(1, 1, 1, 1), dp = c(NA, 2, 0, 1))), c(3L, 4L, 2L, 1L))
  # 3.14 and 3.06 both show as 3.1 at dp = 1
  expect_identical(order(sigfig(c(3.14, 3.06), dp = 1)), 1:2)
  expect_identical(sort(sigfig(c(2, 1, 3), dp = 0), decreasing = TRUE), sigfig(3:1, dp = 0))
  expect_identical(vctrs::vec_match(sigfig(3.14, dp = 1), x), 1L)
  skip_if(getRversion() < "4.2.0")
  expect_identical(match(sigfig(c(3.14, 3.12), dp = c(1, 2)), x), c(1L, NA))
  expect_true(2 %in% sigfig(2))
  expect_false(sigfig(1200, dp = -2) %in% sigfig(1200, dp = 0))
})

test_that("data frames", {
  d <- data.frame(x = sigfig(c(1.5, 2.25, 1.5), dp = c(1, 2, 1)))
  expect_identical(d[2, "x"], sigfig(2.25, dp = 2))
  expect_identical(as.character(format(d)$x), c("1.5", "2.25", "1.5"))
  expect_output(print(d), "2.25")
  expect_identical(rbind(d, d)$x, c(d$x, d$x))
  expect_identical(nrow(unique(d)), 2L)
  expect_identical(merge(d, d[2, , drop = FALSE])$x, sigfig(2.25, dp = 2))
  expect_output(str(d), "sigfig")
})

test_that("tibbles", {
  skip_if_not_installed("tibble")
  skip_if_not_installed("pillar")
  tb <- tibble::tibble(x = sigfig(c(1.5, 22.25, NA), dp = c(1, 2, 1)))
  out <- cli::ansi_strip(format(tb))
  expect_match(out, "<sigfig>", all = FALSE)
  expect_match(out, " 1.5$", all = FALSE)
  expect_match(out, "22.25$", all = FALSE)
  shaft <- pillar::pillar_shaft(tb$x)
  expect_identical(attr(shaft, "align"), "right")
  expect_match(cli::ansi_strip(paste(format(shaft, 20), collapse = "")), "NA")
})

test_that("grouping", {
  skip_if_not_installed("dplyr")
  d <- dplyr::tibble(k = sigfig(c(1.04, 1, 2), dp = 1), v = sigfig(c(1, 2, 3.25), dp = c(1, 2, 2)))
  out <- dplyr::summarise(dplyr::group_by(d, k), v = sum(v))
  expect_identical(format(out$k), c("1.0", "2.0"))
  expect_identical(format(out$v), c("3.0", "3.25"))
  expect_identical(format(dplyr::arrange(d, dplyr::desc(v))$v), c("3.25", "2.00", "1.0"))
  expect_identical(dplyr::if_else(c(TRUE, FALSE), d$v[1:2], 0), sigfig(c(1, 0), dp = c(1, NA)))
})

test_that("base functions treat sigfig vectors as numbers", {
  x <- sigfig(c(3.14159, 1.25, NA, 1234), dp = c(2, 1, 0, -2))
  expect_identical(x[2:1], sigfig(c(1.25, 3.14159), dp = c(1, 2)))
  expect_identical(rev(x), x[4:1])
  expect_identical(sort(x), x[c(2, 1, 4)])
  expect_identical(sort(x, na.last = TRUE), x[c(2, 1, 4, 3)])
  expect_identical(head(x, 2), x[1:2])
  expect_identical(tail(x, 1), x[4])
  expect_identical(c(x[1], x[2]), x[1:2])
  expect_identical(c(x[1], 2), sigfig(c(3.14159, 2), dp = c(2, NA)))
  # Base's c() uses the first argument, giving plain numbers
  expect_identical(c(2, x[1]), c(2, 3.14159))
  expect_identical(as.double(x), c(3.14159, 1.25, NA, 1234))
  expect_identical(as.numeric(x), as.double(x))
  expect_identical(as.vector(x), as.double(x))
  # The displayed values, truncated
  expect_identical(as.integer(x), c(3L, 1L, NA, 1200L))
  expect_identical(as.character(x), c("3.14", "1.2", NA, "1200"))
  expect_identical(format(x), c("3.14", "1.2", "NA", "1200"))
  expect_identical(split(x, c(1, 2, 1, 2)), list(`1` = x[c(1, 3)], `2` = x[c(2, 4)]))
  expect_identical(lapply(as.list(x[1:2]), get_dp), list(2L, 1L))
  expect_identical(diff(sigfig(c(1, 2.5, 4.25), dp = c(0, 1, 2))), sigfig(c(2 - 1, 4.2 - 2.5), dp = c(0, 1)))
  expect_identical(seq_along(x), 1:4)
  expect_identical(which.max(x), 4L)
  expect_identical(rep_len(x[1:2], 3), x[c(1, 2, 1)])

  # Assignment, including past the end and of plain numbers
  y <- x
  y[6] <- sigfig(5, dp = 3)
  expect_identical(y, sigfig(c(3.14159, 1.25, NA, 1234, NA, 5), dp = c(2, 1, 0, -2, NA, 3)))
  y[[1]] <- 7
  expect_identical(y[1], sigfig(7))
  y[2:3] <- c(1, 2)
  expect_identical(get_dp(y)[2:3], c(NA_integer_, NA_integer_))
  expect_error(y[1] <- "a", class = "sigfig_error_type")
  length(y) <- 2
  expect_identical(y, sigfig(c(7, 1)))
  length(y) <- 3
  expect_identical(y, sigfig(c(7, 1, NA)))

  # Counting and grouping
  z <- sigfig(c(1.04, 1, 2, 2.5), dp = c(1, 1, 1, 0))
  expect_identical(c(table(z)), c(`1.0` = 2L, `2` = 1L, `2.0` = 1L))
  expect_identical(tapply(z, c(1, 1, 2, 2), function(v) format(sum(v))), array(c(`1` = "2.0", `2` = "4"), dimnames = list(c("1", "2"))))
  expect_identical(levels(factor(z)), c("1.0", "2", "2.0"))

  # Names and dimensions
  expect_error(names(x) <- letters[1:4], "names")
  names(x) <- NULL
  expect_null(names(x))
  expect_error(c(a = x[1]), "names")
  expect_error(dim(x) <- c(2, 2), "dimensions")

  # Summaries
  s <- summary(sigfig(c(1.25, 2.5, 3.75, NA), dp = 2))
  expect_identical(names(s), c("Min.", "1st Qu.", "Median", "Mean", "3rd Qu.", "Max.", "NA's"))
  expect_identical(unname(c(s)), c("1.25", "1.88", "2.50", "2.50", "3.12", "3.75", "1"))
  expect_identical(unname(c(summary(sigfig(NA)))), c(rep("NA", 6), "1"))
  expect_output(print(s), "1st Qu.")
  expect_output(print(summary(data.frame(x = sigfig(c(1.25, 2.5), dp = 2)))), "Mean")
  expect_output(str(x), "sigfig [1:4] 3.14, 1.2, NA, 1200", fixed = TRUE)
})
