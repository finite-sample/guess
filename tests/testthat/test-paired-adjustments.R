test_that("adjusted gains recover known learning and ignore unpaired responses", {
  # Enumerate all 16 pairs of four-option guesses for each respondent.
  # Of 100 people, 12 go from guessing to knowing and 11 from DK to knowing.
  states <- rep(c("gg", "gk", "gd", "kk", "dg", "dk", "dd"),
                c(35, 12, 8, 19, 6, 11, 9))
  draws <- expand.grid(before = 1:4, after = 1:4, state = states)
  response <- function(state, option) {
    ifelse(state == "g", as.integer(option == 1), ifelse(state == "k", "1", "d"))
  }
  pre <- response(substr(draws$state, 1, 1), draws$before)
  post <- response(substr(draws$state, 2, 2), draws$after)
  # Each item has the same complete cases, in different rows.
  x <- data.frame(A = c(pre, rep(NA, 200)), B = c(rep("1", 200), pre))
  y <- data.frame(A = c(post, rep("1", 200)), B = c(rep(NA, 200), post))
  rownames(x) <- rownames(y) <- paste0("id", seq_len(nrow(x)))
  g <- group_adj(x, y, .25, knowledge_given_dont_know = 0, na_as = "missing")
  l <- lca_adj(x, y, na_as = "missing")
  expect_equal(g$mean_learning, c(A = .23, B = .23))
  expect_identical(dimnames(g$adjusted_responses$post_test), dimnames(x))
  expect_identical(dimnames(l$pre), dimnames(x))
  for (scores in c(g$adjusted_responses, list(l$pre, l$pst))) {
    expect_identical(is.na(scores), is.na(x) | is.na(y))
  }
  expect_equal(colMeans(l$pst - l$pre, na.rm = TRUE),
               c(A = .23, B = .23), tolerance = .001)
})

test_that("adding a DK question cannot create a test for a binary item", {
  a <- rep(c("00", "01", "10", "11"), c(225, 125, 225, 425))
  b <- rep(c("00", "01", "0d", "10", "11", "1d", "d0", "d1", "dd"),
           c(100, 150, 50, 50, 250, 50, 50, 150, 150))
  pre <- data.frame(a = substr(a, 1, 1), b = substr(b, 1, 1))
  post <- data.frame(a = substr(a, 2, 2), b = substr(b, 2, 2))
  fit <- fit_item_lca(pre, post)
  stats <- assess_item_lca_fit(fit, pre, post)$statistics
  expect_equal(stats$df, c(0L, 1L))
  expect_true(is.na(stats["a", "p_value"]))
  # The DK restriction compares pre-test accuracy among those answering
  # incorrectly or saying DK at post-test, excluding pre-test DK.
  ref <- chisq.test(matrix(c(100, 50, 50, 50), 2), correct = FALSE)
  expect_equal(stats["b", "statistic"], unname(ref$statistic), tolerance = 1e-4)
})

test_that("an empty twice-wrong cell does not start the solver at certainty", {
  x <- data.frame(q = rep(c(0, 1, 1), c(30, 10, 60)))
  y <- data.frame(q = rep(c(1, 0, 1), c(30, 10, 60)))
  fit <- fit_item_lca(x, y)
  expect_equal(unname(fit$learning), 2 / 3, tolerance = 1e-5)
  expect_equal(unname(fit$params["gamma", "q"]), .7, tolerance = 1e-5)
})
