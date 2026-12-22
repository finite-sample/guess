test_that("adjustments match items by name and preserve pre-test order", {
  cells <- c("00", "01", "0d", "10", "11", "1d", "d0", "d1", "dd")
  pairs <- data.frame(
    B = rep(cells, c(10, 20, 10, 10, 100, 10, 5, 15, 20)),
    A = rep(cells, c(20, 30, 10, 20, 50, 10, 10, 30, 20))
  )
  pre <- as.data.frame(lapply(pairs, substr, 1, 1))
  post <- as.data.frame(lapply(pairs, substr, 2, 2))
  swapped <- post[c("A", "B")]

  expect_equal(lca_adj(pre, swapped), lca_adj(pre, post))
  for (adjust in list(group_adj, stnd_cor)) {
    reference <- adjust(pre, post, c(.25, .5))
    expect_equal(adjust(pre, swapped, c(.25, .5)), reference)
    expect_equal(adjust(pre, post, c(A = .5, B = .25)), reference)
    expect_equal(adjust(pre, swapped, .25), adjust(pre, post, rep(.25, 2)))
  }
})

test_that("ambiguous item assignments fail before adjustment", {
  pre <- data.frame(A = c(0, 1), B = c(1, 0))
  wrong <- data.frame(A = c(0, 1), C = c(1, 0))
  expect_error(lca_adj(pre, wrong), "same item names")
  for (adjust in list(group_adj, stnd_cor)) {
    expect_error(adjust(pre, wrong, .25), "same item names")
    expect_error(adjust(pre, pre, c(A = .5, A = .25)), "names")
    expect_error(adjust(pre, pre, c(A = .5, C = .25)), "names")
    expect_error(adjust(pre, pre, rep(.25, 3)), "length")
  }
})
