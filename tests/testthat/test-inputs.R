make <- function() {
  set.seed(2)
  d <- data.frame(id = rep(1:5, each = 30), t = rep(1:30, 5))
  d$y <- ave(rnorm(150), d$id, FUN = cumsum)
  d
}

test_that("missing values and repeated periods stop", {
  d <- make()
  d$y[12] <- NA
  expect_error(xtrec(d, "y", "id", "t"), "row\\(s\\) 12")
  expect_error(xtrec(d, "y", "id", "t", robust = TRUE), "row\\(s\\) 12")
  d <- make()
  d$t[2] <- 1
  expect_error(xtrec(d, "y", "id", "t"), "more than once")
  d <- make()
  d$t[2] <- NA
  expect_error(xtrec(d, "y", "id", "t"), "missing")
})

test_that("a period missing in every panel gives a warning only", {
  d <- make()
  d <- d[d$t != 15, ]
  expect_warning(a <- xtrec(d, "y", "id", "t"), "skips")
  d$t <- ave(d$t, d$id, FUN = seq_along)
  expect_equal(a$statistic, xtrec(d, "y", "id", "t")$statistic)
  d$t <- 2000 + 5 * d$t
  expect_silent(xtrec(d, "y", "id", "t"))
})

test_that("maxlag without robust gives a warning", {
  expect_warning(xtrec(make(), "y", "id", "t", maxlag = 2), "robust = TRUE")
})
