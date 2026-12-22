test_that("score methods give the specified odds on a short test", {
  pre <- data.frame(a = 1, b = 1, c = 1, d = 0)
  post <- data.frame(a = 1, b = 1, c = 1, d = 1)
  # Pre/post odds are 3 and 9999 under clipping, 7/3 and 9 with half-counts.
  expect_equal(unname(cross_sectional_learning_score(pre, post)), 3333 / 3334)
  for (method in c("clip", "empirical")) {
    odds <- if (method == "clip") c(3, 9999) else c(7 / 3, 9)
    expect_equal(unname(estimate_logit_score(pre, method = method)), log(odds[1]))
    gain <- cross_sectional_learning(pre, post, method = method)
    expect_equal(unname(gain), log(odds[2] / odds[1]))
    score <- cross_sectional_learning_score(pre, post, method = method)
    expect_equal(unname(score), odds[2] / sum(odds))
    missing <- data.frame(a = NA, b = NA, c = NA, d = NA)
    expect_true(is.na(cross_sectional_learning_score(
      pre, missing, na_as = "missing", method = method
    )))
  }
  expect_error(cross_sectional_learning_score(pre, post, method = "unknown"))
})
