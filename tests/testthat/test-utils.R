test_that(".orthogonalize() keeps the first of collinear columns", {
  x <- cbind(a = c(1, -1, 2, -2), b = 0, c = c(2, -2, 4, -4),
             d = c(1, 1, -1, -1), e = c(2, 0, 1, -3))
  result <- .orthogonalize(x)
  expect_equal(result$kept, c(1, 4))
  # b is all zeros, so it is dropped but not reported; e is a + d
  expect_equal(result$collinear, c(3, 5))
  expect_equal(result$q %*% result$r, unname(x[, c("a", "d")]),
               ignore_attr = TRUE)
  expect_equal(crossprod(result$q), diag(2))
  expect_length(.orthogonalize(x[, 0])$kept, 0)
})

test_that("p-values and checks of arguments", {
  expect_equal(.t_pvalue(c(-2, 2), 5), rep(2 * pt(-2, 5), 2))
  expect_error(.validate_logical_args("yes", "notyet"), "notyet must be")
  expect_error(.validate_logical_args(NA, "notyet"), "notyet must be")
})

test_that(".t_pvalue() is NA without degrees of freedom, and gives no warning", {
  expect_no_warning(p <- .t_pvalue(c(1, 2), c(0, 5)))
  expect_equal(p, c(NA, 2 * pt(-2, 5)))
})
