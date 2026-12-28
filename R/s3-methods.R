#' S3 Methods for guess Objects
#'
#' Print, summary, and coef methods for guess model fits
#' and cross-validation results.

# =============================================================================
# guess_fit class (model fit results)
# =============================================================================

#' Create a guess_fit object
#'
#' @param params parameter matrix (rows = parameters, cols = items)
#' @param learning learning estimates vector
#' @param n_items number of items
#' @param n_obs total observations
#' @param model_type "nodk" or "dk"
#' @param diagnostics optimizer diagnostics by item
#' @param aggregate optional separately fitted aggregate counts
#' @param call original function call
#' @return object of class "guess_fit"
#' @keywords internal
new_guess_fit <- function(params, learning, n_items, n_obs,
                          model_type, diagnostics = NULL,
                          aggregate = NULL, call = NULL) {
  if (is.null(names(learning)) && length(learning) == ncol(params)) {
    names(learning) <- colnames(params)
  }
  structure(
    list(
      params = params,
      learning = learning,
      n_items = n_items,
      n_obs = n_obs,
      model_type = model_type,
      diagnostics = diagnostics,
      aggregate = aggregate,
      call = call
    ),
    class = "guess_fit"
  )
}

print_perfect_post <- function(diagnostics) {
  lower <- diagnostics$perfect_post_lower
  for (i in which(lower < 1)) {
    cat(sprintf(
      "%s: perfect post-test. Compatible learning ranges from %g to 1.\n",
      rownames(diagnostics)[i], lower[i]
    ))
  }
}

#' Print method for guess_fit
#'
#' @param x guess_fit object
#' @param ... ignored
#' @return invisible(x)
#' @export
print.guess_fit <- function(x, ...) {
  cat("LCA Model Fit\n")
  cat(rep("-", 40), "\n", sep = "")
  cat("Items:", x$n_items, " | Observations:", x$n_obs, "\n")
  cat("Model:", if (x$model_type == "dk") "With Don't Know" else "Without Don't Know", "\n\n")

  cat("Learning estimates:\n")
  learning <- as.numeric(x$learning)
  names(learning) <- colnames(x$params)
  print(round(learning, 3))
  print_perfect_post(x$diagnostics)

  cat("\nUse summary() for parameter details, coef() to extract parameters.\n")
  invisible(x)
}

#' Print method for item-level goodness-of-fit diagnostics
#'
#' @param x A `guess_gof` object.
#' @param ... Ignored.
#' @return `x`, invisibly.
#' @export
print.guess_gof <- function(x, ...) {
  cat("Item-level Pearson goodness-of-fit diagnostics\n")
  print(x$statistics)
  cat("\nUse $observed, $expected, and $residuals for cell-level diagnostics.\n")
  invisible(x)
}

#' Extract coefficients from guess_fit
#'
#' @param object guess_fit object
#' @param ... ignored
#' @return parameter matrix
#' @export
coef.guess_fit <- function(object, ...) {
  object$params
}

# =============================================================================
# guess_cv class (cross-validation results)
# =============================================================================

#' Create a guess_cv object
#'
#' @param fold_results data.frame of per-fold results
#' @param mean_ll mean log-likelihood
#' @param total_ll total log-likelihood
#' @param perplexity perplexity
#' @param se standard error of perplexity across folds, if available
#' @param cv_type cross-validation unit
#' @param k number of folds
#' @param fold_id integer vector mapping each input row to its held-out fold
#' @param call original function call
#' @return object of class "guess_cv"
#' @keywords internal
new_guess_cv <- function(fold_results, mean_ll, total_ll, perplexity, se,
                         cv_type, k, fold_id = NULL, call = NULL) {
  structure(
    list(
      fold_results = fold_results,
      mean_ll = mean_ll,
      total_ll = total_ll,
      perplexity = perplexity,
      se = se,
      cv_type = cv_type,
      k = k,
      fold_id = fold_id,
      call = call
    ),
    class = "guess_cv"
  )
}

#' Print method for guess_cv
#'
#' @param x guess_cv object
#' @param ... ignored
#' @return invisible(x)
#' @export
print.guess_cv <- function(x, ...) {
  cat(x$k, "-Fold Cross-Validation (over ", x$cv_type, ")\n", sep = "")
  cat(rep("-", 45), "\n", sep = "")

  cat("\nHeld-out Performance:\n")
  cat("  Perplexity:     ", format(round(x$perplexity, 3), nsmall = 3), "\n", sep = "")
  cat("  Mean LL/obs:    ", format(round(x$mean_ll, 4), nsmall = 4), "\n", sep = "")
  if (!is.na(x$se)) {
    cat("  SE:             ", format(round(x$se, 4), nsmall = 4), "\n", sep = "")
  }

  cat("\nInterpretation: Lower perplexity = better fit.\n")
  cat("Use $fold_results for per-fold details.\n")

  invisible(x)
}

#' Summarize fitted models and diagnostics
#'
#' Save the result of `summary()` to inspect full-precision values. Only
#' `print()` rounds the estimates.
#'
#' @param object A fit from [fit_item_lca()], [fit_item_lca_counts()],
#'   [fit_person_lca()], [assess_item_lca_fit()] or [cv_individual_lca()].
#' @param x A summary returned by one of these methods.
#' @param ... Ignored.
#' @return A named list of class `summary.guess_fit` (item estimates,
#'   unweighted `mean_learning`, `diagnostics` and `n_converged`),
#'   `summary.guess_person_fit` (population `learning`, class probabilities,
#'   guessing rates, log likelihood, convergence, final maximum absolute
#'   parameter change `max_change` and `tolerance`), `summary.guess_gof`
#'   (item `statistics`) or `summary.guess_cv` (held-out scores and
#'   `fold_results`). Print methods return `x` invisibly.
#'
#'   Each object and summary includes `coverage`. Of `n_input` people,
#'   `n_selected` passed the subgroup filter and `n_contributors` supplied at
#'   least one observed pre/post item pair. `n_pairs` sums the observed counts
#'   `by_item`. `n_omitted` is the difference between `n_possible` (selected
#'   people times `n_items`) and `n_pairs`. The `missing_policy` field records
#'   whether NA responses are observed don't knows (`"dk"`), omitted
#'   (`"omit"`) or rejected (`"error"`). `pairing` records `"position"`,
#'   `"row_names"` or `"counts"`. Unavailable count-only information is `NA`.
#' @examples
#' sim <- simulate_lca(n = 300, n_items = 4, seed = 123)
#' s <- summary(fit_person_lca(sim$pre, sim$post))
#' s$coverage$by_item
#' print(s)
#' @md
#' @name guess_summaries
NULL

#' @rdname guess_summaries
#' @export
summary.guess_fit <- function(object, ...) {
  out <- object[c("learning", "params", "model_type", "diagnostics", "coverage")]
  out$mean_learning <- mean(object$learning)
  out$n_converged <- sum(object$diagnostics$convergence == 0L)
  structure(out, class = "summary.guess_fit")
}

#' @rdname guess_summaries
#' @export
print.summary.guess_fit <- function(x, ...) {
  cat(sprintf("Mean learning across items  %.4f\n", x$mean_learning))
  print_coverage(x$coverage)
  cat(x$n_converged, "of", x$coverage$n_items, "item fits converged\n")
  cat("\nLearning Estimates (gk", if (x$model_type == "dk") " + dk" else "", "):\n", sep = "")
  print(round(x$learning, 4))
  print_perfect_post(x$diagnostics)
  cat("\nParameter estimates\n")
  print(round(x$params, 4))
  invisible(x)
}

#' @rdname guess_summaries
#' @export
summary.guess_person_fit <- function(object, ...) {
  out <- object[c(
    "class_priors", "gamma", "log_likelihood", "converged", "iterations",
    "max_change", "tolerance", "coverage"
  )]
  out$learning <- unname(object$class_priors["gk"])
  structure(out, class = "summary.guess_person_fit")
}

#' @rdname guess_summaries
#' @export
print.summary.guess_person_fit <- function(x, ...) {
  cat(sprintf("Person-level learning  %.4f\n", x$learning))
  print_coverage(x$coverage)
  status <- if (x$converged) "Converged in" else "Did not converge after"
  cat(sprintf("%s %d iterations | log likelihood %.2f\n", status, x$iterations, x$log_likelihood))
  invisible(x)
}

#' @rdname guess_summaries
#' @export
summary.guess_gof <- function(object, ...) {
  structure(object[c("statistics", "coverage")], class = "summary.guess_gof")
}

#' @rdname guess_summaries
#' @export
print.summary.guess_gof <- function(x, ...) {
  cat("Item-level Pearson goodness of fit\n")
  print_coverage(x$coverage)
  print(x$statistics)
  if (all(x$statistics$df == 0L)) {
    cat("No p-values available because the binary model has zero degrees of freedom.\n")
  }
  invisible(x)
}

#' @rdname guess_summaries
#' @export
summary.guess_cv <- function(object, ...) {
  out <- object[c("k", "cv_type", "perplexity", "mean_ll", "total_ll", "se",
                  "fold_results", "coverage")]
  structure(out, class = "summary.guess_cv")
}

#' @rdname guess_summaries
#' @export
print.summary.guess_cv <- function(x, ...) {
  cat(sprintf("%d-fold cross-validation over %s\n", x$k, x$cv_type))
  print_coverage(x$coverage)
  cat(sprintf("Perplexity %.4f | mean log likelihood per pair %.5f\n", x$perplexity, x$mean_ll))
  cat(sprintf("Total log likelihood %.2f\n", x$total_ll))
  if (is.na(x$se)) {
    cat("No standard error reported because fold scores are dependent.\n")
  } else {
    cat(sprintf("Standard error %.5f\n", x$se))
  }
  print(x$fold_results, row.names = FALSE)
  invisible(x)
}
