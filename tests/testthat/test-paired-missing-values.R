context("test-paired-missing-values")

# ggplot2 removes missing values before a stat is computed. A paired test on the
# plot must still compare each subject with itself.

.plot_p <- function(layer, data, mapping = ggplot2::aes(time, y)) {
  p <- ggplot2::ggplot(data, mapping) + ggplot2::geom_boxplot() + layer
  suppressWarnings(ggplot2::ggplot_build(p))$data[[2]]$p
}

before <- c(12.1, NA, 8.4, 15.2, 10.9, 9.3, 13.8, 11.0, 7.6, 14.1, 10.2, 12.7)
after <- c(13.0, 11.5, 9.6, 15.9, 12.1, 10.1, 14.9, 12.2, NA, 14.8, 11.5, 13.4)
.long <- function(before, after) {
  data.frame(
    time = factor(rep(c("before", "after"), c(length(before), length(after))),
      levels = c("before", "after")
    ),
    y = c(before, after)
  )
}

test_that("stat_compare_means() pairs the right rows when values are missing", {
  d <- .long(before, after)
  p.t <- stats::t.test(before, after, paired = TRUE)$p.value
  p.w <- suppressWarnings(stats::wilcox.test(before, after, paired = TRUE)$p.value)
  expect_equal(.plot_p(stat_compare_means(paired = TRUE, method = "t.test"), d), p.t)
  expect_equal(.plot_p(stat_compare_means(paired = TRUE), d), p.w)
})

test_that("geom_pwc() pairs the right rows when values are missing", {
  d <- .long(before, after)
  p.t <- stats::t.test(before, after, paired = TRUE)$p.value
  p <- .plot_p(geom_pwc(method = "t_test", method.args = list(paired = TRUE)), d)
  expect_equal(unique(p), p.t, tolerance = 0.01)
})

test_that("a different number of missing values per group is handled", {
  before2 <- replace(before, 5, NA)
  d <- .long(before2, after)
  p.t <- stats::t.test(before2, after, paired = TRUE)$p.value
  expect_equal(.plot_p(stat_compare_means(paired = TRUE, method = "t.test"), d), p.t)
})

test_that("grouped plots pair within each x position", {
  d <- rbind(
    cbind(.long(before, after), dose = "1"),
    cbind(.long(after[12:1], before[12:1] + 1), dose = "2")
  )
  p <- .plot_p(
    stat_compare_means(paired = TRUE, method = "t.test"), d,
    ggplot2::aes(dose, y, fill = time)
  )
  expect_equal(p, c(
    stats::t.test(before, after, paired = TRUE)$p.value,
    stats::t.test(after, before + 1, paired = TRUE)$p.value
  ))
})

test_that("arguments of the test still work", {
  d <- .long(before, after)
  p.w <- suppressWarnings(
    stats::wilcox.test(before, after, paired = TRUE, exact = FALSE, correct = FALSE)$p.value
  )
  p <- .plot_p(
    stat_compare_means(paired = TRUE, method.args = list(exact = FALSE, correct = FALSE)), d
  )
  expect_equal(p, p.w)
})

test_that("the sign test pairs the right rows", {
  p <- .plot_p(geom_pwc(method = "sign_test"), .long(before, after))
  # all 10 complete pairs increase
  expect_equal(unique(p), 2 * 0.5^10, tolerance = 0.01)
})

test_that("values outside the axis limits are missing for the whole pair", {
  x <- replace(before, 2, 11)
  y <- replace(after, 9, 8)
  p <- ggplot2::ggplot(.long(x, y), ggplot2::aes(time, y)) +
    stat_compare_means(paired = TRUE, method = "t.test") +
    ggplot2::ylim(8.5, 15.5)
  ok <- function(v) replace(v, v < 8.5 | v > 15.5, NA)
  expect_equal(
    suppressWarnings(ggplot2::ggplot_build(p))$data[[1]]$p,
    stats::t.test(ok(x), ok(y), paired = TRUE)$p.value
  )
})

test_that("a one-sided test keeps its direction when rows are sorted by subject", {
  d <- .long(replace(before, 1, NA), after)
  d$subject <- rep(1:12, 2)
  d <- d[order(d$subject), ]
  p <- .plot_p(
    stat_compare_means(paired = TRUE, method = "t.test", method.args = list(alternative = "less")), d
  )
  expect_equal(p, suppressWarnings(compare_means(
    y ~ time, d, paired = TRUE, method = "t.test", alternative = "less"
  ))$p)
})

test_that("geom_pwc() still pairs by a given id", {
  d <- .long(before, after)
  d$id <- rep(1:12, 2)
  p <- ggplot2::ggplot(d[rev(seq_len(nrow(d))), ], ggplot2::aes(time, y)) +
    geom_pwc(ggplot2::aes(id = id), method = "t_test", method.args = list(paired = TRUE, id = "id"))
  expect_equal(
    unique(suppressWarnings(ggplot2::ggplot_build(p))$data[[1]]$p),
    stats::t.test(before, after, paired = TRUE)$p.value,
    tolerance = 0.01
  )
})

test_that("no wrong p-value is drawn when a third group has another length", {
  d <- rbind(
    .long(before, after),
    data.frame(time = "later", y = seq(10, 15, length.out = 11))
  )
  p <- ggplot2::ggplot(d, ggplot2::aes(time, y)) +
    geom_pwc(method = "t_test", method.args = list(paired = TRUE))
  b <- tryCatch(suppressWarnings(ggplot2::ggplot_build(p))$data[[1]], error = function(e) NULL)
  expect_true(is.null(b) || is.null(b$p) || !any(abs(b$p - 0.2419) < 1e-3))
})

test_that("nothing changes when no value is missing", {
  d <- data.frame(PANEL = factor(1), x = c(1, 1, 2, 2), group = c(1, 1, 2, 2), y = 1:4)
  expect_identical(ggpubr:::.number_rows(d), d)
  expect_identical(ggpubr:::.restore_missing_rows(d), d)
  d$y[2] <- NA
  res <- ggpubr:::.restore_missing_rows(subset(ggpubr:::.number_rows(d), !is.na(y)))
  expect_equal(res$y, d$y)
  expect_equal(res$x, d$x)
})
