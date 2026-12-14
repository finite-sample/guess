paired_example <- function() {
  sim <- simulate_lca(
    n = 300, n_items = 4,
    gg = 0.4, gk = 0.3, kk = 0.3,
    gamma = c(0.15, 0.25, 0.35, 0.45), seed = 123
  )
  sim$pre[1:10, 1] <- NA
  sim$post[1, ] <- NA
  sim
}

test_that("summaries return reusable results and report the analyzed sample", {
  sim <- paired_example()
  item <- fit_item_lca(sim$pre, sim$post, na_as = "missing")
  person <- fit_person_lca(sim$pre, sim$post)
  gof <- assess_item_lca_fit(item, sim$pre, sim$post, na_as = "missing")
  cv <- cv_individual_lca(sim$pre, sim$post, k = 3, seed = 123, na_as = "missing")

  for (fit in list(item, person, gof, cv)) {
    expect_silent(out <- summary(fit))
    expect_s3_class(out, paste0("summary.", class(fit)))
    expect_equal(out$coverage$n_contributors, 299)
    expect_equal(out$coverage$n_selected, 300)
    expect_equal(out$coverage$n_pairs, 1187)
    expect_equal(out$coverage$n_omitted, 13)
    expect_equal(out$coverage$pairing, "position")
    expect_equal(out$coverage$missing_policy, "omit")
    expect_output(print(out), "1,187 of 1,200")
  }
  expect_equal(summary(item)$mean_learning, mean(item$learning))
  expect_equal(summary(item)$diagnostics, item$diagnostics)
  expect_equal(summary(item)$n_converged, 4L)
  expect_equal(summary(person)$learning, unname(person$class_priors["gk"]))
  expect_equal(summary(person)$log_likelihood, person$log_likelihood)
  expect_false("posterior" %in% names(summary(person)))
  expect_equal(summary(gof)$statistics, gof$statistics)
  expect_output(print(summary(gof)), "zero degrees of freedom")
  expect_equal(summary(cv)$fold_results, cv$fold_results)
  expect_equal(summary(cv)$mean_ll, sum(cv$fold_results$test_ll) / 1187)
  expect_output(print(summary(cv)), "dependent")
})

test_that("a subgroup, observed DK, and counts-only data have distinct denominators", {
  sim <- paired_example()
  selected <- seq_len(300) %% 2 == 0
  fit <- fit_item_lca(
    sim$pre, sim$post, subgroup = selected, na_as = "missing", include_aggregate = TRUE
  )
  out <- summary(fit)
  expect_equal(out$coverage$n_input, 300)
  expect_equal(out$coverage$n_selected, 150)
  expect_equal(out$coverage$n_pairs, 595)
  expect_equal(out$coverage$n_omitted, 5)
  expect_equal(out$coverage$n_contributors, 150)
  count_fit <- fit_item_lca_counts(
    count_item_transitions(sim$pre, sim$post, subgroup = selected, na_as = "missing")
  )
  expect_equal(coef(count_fit), coef(fit))
  expect_true(is.na(summary(count_fit)$coverage$n_contributors))
  expect_output(print(summary(count_fit)), "Counts only")
  dk <- simulate_lca_dk(n = 1000, n_items = 2, seed = 804)
  dk$pre[1, 1] <- NA
  result <- summary(fit_item_lca(dk$pre, dk$post))
  expect_equal(result$coverage$missing_policy, "dk")
  expect_equal(result$coverage$n_pairs, 2000)
  expect_equal(result$coverage$n_omitted, 0)
})

test_that("a common row permutation preserves paired estimates and respondent identity", {
  sim <- paired_example()
  ids <- paste0("person", seq_len(300))
  rownames(sim$pre) <- rownames(sim$post) <- ids
  p <- rev(seq_len(300))
  item <- fit_item_lca(sim$pre, sim$post, na_as = "missing")
  person <- fit_person_lca(sim$pre, sim$post)
  shuffled_item <- fit_item_lca(sim$pre[p, ], sim$post[p, 4:1], na_as = "missing")
  shuffled_person <- fit_person_lca(sim$pre[p, ], sim$post[p, 4:1])
  expect_equal(coef(shuffled_item), coef(item))
  expect_equal(coef(shuffled_person), coef(person), tolerance = 1e-10)
  expect_equal(shuffled_person$posterior[ids, ], person$posterior, tolerance = 1e-10)
  expect_equal(summary(person)$coverage$pairing, "row_names")
  expect_equal(summary(shuffled_person)$coverage, summary(person)$coverage)
  expect_silent(lca_se(sim$pre, sim$post, n_resamples = 2L, seed = 1, na_as = "missing"))
  cv <- cv_individual_lca(sim$pre, sim$post, seed = 12, k = 3L, na_as = "missing")
  expect_equal(summary(cv)$coverage$pairing, "row_names")
})

test_that("mismatched respondent IDs cannot silently change pre-post pairings", {
  sim <- paired_example()
  pre <- sim$pre
  post <- sim$post
  rownames(pre) <- rownames(post) <- paste0("id", seq_len(300))
  wrong <- post[300:1, ]
  fit <- fit_item_lca(pre, post, na_as = "missing")
  bad <- "guess_pairing_error"
  expect_error(fit_item_lca(pre, wrong), class = bad)
  expect_error(fit_person_lca(pre, wrong), class = bad)
  expect_error(assess_item_lca_fit(fit, pre, wrong), class = bad)
  expect_error(cv_individual_lca(pre, wrong, k = 3), class = bad)
  expect_error(score_individual_lca(fit, pre, wrong), class = bad)
  expect_error(lca_se(pre, wrong, n_resamples = 2L), class = bad)
  expect_error(stnd_cor(pre, wrong, rep(0.25, 4)), class = bad)
  expect_error(group_adj(pre, wrong, rep(0.25, 4)), class = bad)
  rownames(post)[1] <- "other"
  expect_error(count_item_transitions(pre, post), class = bad)
})

test_that("automatic labels alone do not establish respondent identity", {
  sim <- paired_example()
  post <- sim$post
  rownames(post) <- as.character(seq_len(nrow(post)))
  fit <- fit_person_lca(sim$pre, post)
  expect_equal(summary(fit)$coverage$pairing, "position")
  expect_lt(summary(fit)$max_change, summary(fit)$tolerance)
  rownames(post) <- paste0("id", seq_len(nrow(post)))
  err <- expect_error(fit_person_lca(sim$pre, post), class = "guess_pairing_error")
  expect_equal(err$first_mismatch, 1L)
  expect_error(cross_sectional_learning(sim$pre, post), class = "guess_pairing_error")
  expect_error(lca_adj(sim$pre, post), class = "guess_pairing_error")
})

test_that("mixed frame types preserve pairing through resampling", {
  skip_if_not_installed("tibble")
  sim <- simulate_lca(n = 300, n_items = 3, seed = 1)
  cv <- function(x, y) cv_individual_lca(x, y, k = 3, seed = 1)$fold_results
  boot <- function(x, y) lca_se(x, y, n_resamples = 3, seed = 1)
  for (run in list(cv, boot)) {
    expected <- run(sim$pre, sim$post)
    expect_equal(run(tibble::as_tibble(sim$pre), sim$post), expected)
    expect_equal(run(sim$pre, tibble::as_tibble(sim$post)), expected)
    reversed <- sim$post[rev(seq_len(nrow(sim$post))), ]
    expect_error(run(tibble::as_tibble(sim$pre), reversed), class = "guess_pairing_error")
  }
})
