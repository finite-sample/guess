test_that("group gains retain the wrong-answer penalty without any correct answers", {
  pre <- data.frame(a = c("0", "d", NA), b = c(1, 0, NA))
  post <- data.frame(b = c(0, 0, 1), a = c("1", "d", "1"))
  fit <- group_adj(pre, post, c(b = 0.5, a = 0.25), na_as = "missing")
  expect_equal(fit$mean_learning, c(a = 2 / 3, b = -1))
  expect_equal(fit$adjusted_responses$pre_test$a, c(-1 / 3, 0.03, NA))
  expect_equal(group_adj(data.frame(i = 0), data.frame(i = 1), 0)$mean_learning, c(i = 1))
})
