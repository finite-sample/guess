test_that("only pooled rows can be named aggregate", {
  x <- data.frame(first = 0:1, aggregate = 0:1)
  for (pool in c(FALSE, TRUE)) {
    expect_error(fit_item_lca(x, x, include_aggregate = pool), "cannot be named")
  }
})

test_that("a perfect post-test can leave learning undetermined despite convergence", {
  counts <- rbind(perfect = c(0, 40, 0, 60), ordinary = c(90, 120, 30, 160))
  colnames(counts) <- c("x00", "x01", "x10", "x11")
  fit <- fit_item_lca_counts(counts)
  expect_equal(fit$diagnostics$convergence, c(0L, 0L))
  expect_equal(fit$diagnostics$perfect_post_lower, c(0.4, NA_real_))
  expect_output(print(fit), "perfect: perfect post-test.*0.4 to 1")
  expect_output(print(summary(fit)), "perfect: perfect post-test.*0.4 to 1")
  expect_equal(unname(fit$learning["ordinary"]), 0.3, tolerance = 1e-5)
})

test_that("a manual start cannot bypass the empty item check", {
  x <- data.frame(a = 0:1, b = NA_real_)
  start <- list(class_priors = c(gg = 0.3, gk = 0.3, kk = 0.4), gamma = c(a = 0.2, b = 0.3))
  expect_error(fit_person_lca(x, x), "empty: b")
  expect_error(fit_person_lca(x, x, start = start), "empty: b")
  expect_error(fit_person_lca(x["b"], x["b"]), "No complete")
})
