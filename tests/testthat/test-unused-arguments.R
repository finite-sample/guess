test_that("unused arguments are identified without evaluating them", {
  functions <- list(
    count_transitions, count_item_transitions, fit_item_lca, fit_item_lca_counts,
    assess_item_lca_fit, fit_person_lca, score_individual_lca, cv_individual_lca
  )
  for (fun in functions) {
    evaluated <- FALSE
    error <- tryCatch(
      fun(misspelled = {
        evaluated <- TRUE
      }),
      error = identity
    )
    expect_match(conditionMessage(error), "misspelled")
    expect_false(evaluated)
  }
})
