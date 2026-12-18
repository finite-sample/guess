test_that("guessing corrections reject undefined weights and retain valid scores", {
  x <- data.frame(A = c(1, 0, 0, 1), B = c(1, 0, 0, 0))
  y <- data.frame(A = c(1, 1, 0, 1), B = c(1, 1, 1, 1))
  expect_error(group_adj(x, y, 1), "guessing_probability")
  expect_error(group_adj(x, y, c(.25, 1)), "guessing_probability")
  expect_equal(group_adj(x, y, 0)$mean_learning, colMeans(y - x))
  expect_equal(group_adj(x, y, .5)$mean_learning[["B"]], 1.5)
  expect_error(stnd_cor(x, y, .25, item_names = "only"), "item_names")
})

test_that("bootstrap columns identify the items and the pooled fit", {
  x <- simulate_lca(300, n_items = 2, seed = 122)
  names(x$pre) <- names(x$post) <- c("B", "A")
  out <- lca_se(x$pre, x$post[2:1], n_resamples = 5, seed = 720)
  expect_identical(colnames(out$parameter_standard_error), c("B", "A"))
  expect_identical(colnames(out$mean_learning), c("B", "A", "aggregate"))
  expect_identical(colnames(out$learning_standard_error), colnames(out$mean_learning))
})

test_that("simulators preserve caller RNG state and reject missing probabilities", {
  for (simulate in list(simulate_lca, simulate_lca_dk)) {
    set.seed(173)
    before <- .Random.seed
    result <- simulate(n = 30, seed = 123)
    expect_identical(.Random.seed, before)
    expect_identical(simulate(n = 30, seed = 123), result)
    expect_error(simulate(n = 30, gamma = NA_real_), "gamma")
    expect_error(simulate(n = 30, n_items = 2, gamma = c(.25, NA)), "gamma")
  }
})
