# Negative lengths mark automatic row names, even though row.names() displays 1:n.
pairing_mode <- function(pre_test, post_test) {
  if (.row_names_info(pre_test, 1L) > 0L && .row_names_info(post_test, 1L) > 0L) {
    "row_names"
  } else {
    "position"
  }
}

validate_pairing <- function(pre_test, post_test) {
  if (nrow(pre_test) != nrow(post_test)) {
    stop("pre_test and post_test must have the same number of rows.", call. = FALSE)
  }
  if (!identical(row.names(pre_test), row.names(post_test))) {
    first <- which(row.names(pre_test) != row.names(post_test))[1L]
    rlang::abort(
      paste0("Respondent row names differ at row ", first,
             ". Align both tests by respondent ID before analysis."),
      class = "guess_pairing_error", first_mismatch = first
    )
  }
}

sample_coverage <- function(by_item, n_input = NA_integer_, n_selected = n_input,
                            n_contributors = n_selected, pairing = "counts",
                            policy = NA_character_) {
  n_possible <- as.double(n_selected) * length(by_item)
  n_pairs <- sum(by_item)
  list(
    n_input = n_input, n_selected = n_selected, n_contributors = n_contributors,
    n_items = length(by_item), by_item = by_item, n_pairs = n_pairs,
    n_possible = n_possible, n_omitted = n_possible - n_pairs,
    pairing = pairing, missing_policy = policy
  )
}

response_coverage <- function(pre_test, post_test, policy, by_item, subgroup = NULL) {
  selected <- if (is.null(subgroup)) seq_len(nrow(pre_test)) else which(subgroup)
  n <- length(selected)
  contributors <- n
  # Only need joint missingness across items when no item covers every person.
  if (policy == "omit" && all(by_item < n)) {
    observed <- logical(n)
    for (item in names(pre_test)) {
      pre <- normalize_responses(pre_test[[item]][selected], policy)
      post <- normalize_responses(post_test[[item]][selected], policy)
      observed <- observed | (!is.na(pre) & !is.na(post))
    }
    contributors <- sum(observed)
  }
  pairing <- pairing_mode(pre_test, post_test)
  sample_coverage(by_item, nrow(pre_test), n, contributors, pairing, policy)
}

print_coverage <- function(x) {
  fmt <- function(n) format(n, big.mark = ",", scientific = FALSE, trim = TRUE)
  if (x$pairing == "counts") {
    cat("Counts only |", fmt(x$n_pairs), "pairs | respondent totals unknown\n")
    return(invisible(x))
  }
  if (x$n_selected < x$n_input) {
    cat(fmt(x$n_selected), "of", fmt(x$n_input), "people selected\n")
  }
  cat(fmt(x$n_contributors), "of", fmt(x$n_selected), "people contributed |", x$n_items, "items\n")
  cat(fmt(x$n_pairs), "of", fmt(x$n_possible), "pairs observed |", fmt(x$n_omitted), "omitted\n")
  rows <- if (x$pairing == "row_names") "matching row names" else "position"
  cat("Rows paired by", rows, "| columns by item name\n")
  handling <- switch(x$missing_policy,
    dk = "NA counted as don't know",
    omit = "Incomplete pairs omitted",
    error = "Incomplete pairs rejected"
  )
  cat(handling, "\n", sep = "")
  invisible(x)
}
