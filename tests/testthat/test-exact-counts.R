test_that("both simulators require exact numbers of respondents and items", {
  for (simulate in list(simulate_lca, simulate_lca_dk)) {
    for (error in c(-1e-9, 1e-9)) {
      expect_error(simulate(10 + error, 3), "'n'")
      expect_error(simulate(10, 3 + error), "'n_items'")
    }
    sample_data <- simulate(10, 3, seed = 123)
    expect_identical(dim(sample_data$pre), c(10L, 3L))
    expect_identical(dim(sample_data$post), c(10L, 3L))
  }
})

test_that("fitting and validation reject fractional counts before computation", {
  responses <- data.frame(item = c(0, 1, 0, 1))
  count <- 3 - 1e-9
  expect_error(cv_individual_lca(responses, responses, k = count), "'k'")
  expect_error(lca_se(responses, responses, n_resamples = count), "'n_resamples'")
  expect_error(fit_person_lca(responses, responses, max_iterations = count), "'max_iterations'")

  params <- c(gg = 0.35, gk = 0.30, kk = 0.35, gamma = 0.25)
  expect_error(validate_recovery(params, n = 20 - 1e-9), "'n'")
  expect_error(validate_recovery(params, n_items = count), "'n_items'")
  expect_error(validate_recovery(params, n_sims = count), "'n_sims'")
})
