#' Compare seroincidence rates between two groups
#'
#' @description
#' Compare seroincidence rates between two groups with a two-sample test.
#' Since we use maximum likelihood estimation (MLE) for each
#' seroincidence estimate and estimates from different strata or data sets
#' are uncorrelated, the standard error for the difference is computed
#' by adding the estimated variances and taking the square root.
#' Where both estimates have model-based standard errors,
#' the statistic is compared against the Gaussian distribution.
#' Where either has a cluster-robust standard error,
#' it is compared against the t distribution instead,
#' on the smaller of the two fits' (number of clusters - 1)
#' degrees of freedom, for the reasons given in [summary.seroincidence()].
#'
#' @param x A `"seroincidence"` object from [est_seroincidence()] or
#'   a `"seroincidence.by"` object from [est_seroincidence_by()]
#' @param y A `"seroincidence"` object from [est_seroincidence()]
#'   (optional if `x` is a `"seroincidence.by"` object)
#' @param coverage Desired confidence interval coverage probability
#'   (default = 0.95)
#' @param verbose Logical indicating whether to print verbose messages
#'   (default = FALSE)
#' @param ... Additional arguments (currently unused)
#' @param ci_dist reference distribution for the p-value and the confidence
#'   interval, when either estimate's standard error is cluster-robust:
#'   * `"t"` (the default) uses the t distribution,
#'     on the smaller of the two fits' (number of clusters - 1)
#'     degrees of freedom.
#'   * `"normal"` uses the Gaussian distribution,
#'     which makes the interval too narrow, and the p-value too small,
#'     when either fit has few clusters.
#'
#'   Has no effect when both standard errors are model-based.
#'   Where either fit has a single cluster, its standard error is missing,
#'   so the p-value and the interval are missing under either setting.
#'
#' @details
#' When comparing two single `"seroincidence"` objects, this function performs a
#' two-sample test and returns results in the standard `htest` format.
#'
#' When applied to a `"seroincidence.by"` object (stratified estimates),
#' the function compares all pairs of strata and returns a nicely formatted
#' table with point estimates for the difference in seroincidence, p-values,
#' and confidence intervals.
#'
#' The test statistic is computed as:
#' \deqn{\frac{\lambda_1 - \lambda_2}{\sqrt{SE_1^2 + SE_2^2}}}
#'
#' where \eqn{\lambda_1} and \eqn{\lambda_2} are the estimated incidence rates,
#' and \eqn{SE_1} and \eqn{SE_2} are their standard errors.
#' It is the `z` statistic of a two-sample z-test when both standard errors
#' are model-based, and the `t` statistic of a two-sample t-test when either
#' is cluster-robust.
#'
#' @return
#' * When comparing two `"seroincidence"` objects: An object of class
#'   `"htest"` containing the test statistic, p-value, confidence interval,
#'   and estimates.
#' * When applied to a `"seroincidence.by"` object: A [tibble::tibble()]
#'   with columns for each pair of strata, the difference in incidence rates,
#'   standard error, the statistic, its degrees of freedom (`NA` where the
#'   statistic is compared against the Gaussian distribution), p-value, and
#'   confidence interval bounds.
#'
#' @export
#' @examples
#' \dontrun{
#' # See inst/examples/exm-compare_seroincidence.R for complete examples
#' }
compare_seroincidence <- function(
    x,
    y = NULL,
    coverage = 0.95,
    verbose = FALSE,
    ci_dist = c("t", "normal"),
    ...) {
  UseMethod("compare_seroincidence")
}

#' @export
compare_seroincidence.default <- function(
    x,
    y = NULL,
    coverage = 0.95,
    verbose = FALSE,
    ci_dist = c("t", "normal"),
    ...) {
  cli::cli_abort(
    c(
      paste0(
        "{.arg x} must be a {.cls seroincidence} or ",
        "{.cls seroincidence.by} object."
      ),
      "x" = "You supplied an object of class {.cls {class(x)}}."
    )
  )
}

#' @export
#' @describeIn compare_seroincidence Compare two single seroincidence
#'   estimates
compare_seroincidence.seroincidence <- function(
    x,
    y = NULL,
    coverage = 0.95,
    verbose = FALSE,
    ci_dist = c("t", "normal"),
    ...) {
  # matched before the summaries below, whose few-cluster warnings would
  # otherwise print ahead of an error about this argument
  ci_dist <- match.arg(ci_dist)

  if (is.null(y)) {
    cli::cli_abort(
      c(
        paste0(
          "When {.arg x} is a {.cls seroincidence} object, ",
          "{.arg y} must also be provided."
        ),
        "x" = "{.arg y} is {.val NULL}."
      )
    )
  }

  if (!inherits(y, "seroincidence")) {
    cli::cli_abort(
      c(
        "{.arg y} must be a {.cls seroincidence} object.",
        "x" = "You supplied an object of class {.cls {class(y)}}."
      )
    )
  }

  # Get summaries for both estimates
  sum_x <- summary(x, coverage = coverage, verbose = FALSE)
  sum_y <- summary(y, coverage = coverage, verbose = FALSE)

  test <- .compare_two_rates(
    lambda_1 = sum_x$incidence.rate,
    lambda_2 = sum_y$incidence.rate,
    se_1 = sum_x$SE,
    se_2 = sum_y$SE,
    cluster_counts = .reported_cluster_counts(sum_x, sum_y),
    coverage = coverage,
    ci_dist = ci_dist
  )

  on_t <- !is.na(test$df)

  # Create htest object
  result <- list(
    statistic = stats::setNames(test$statistic, if (on_t) "t" else "z"),
    parameter = if (on_t) c(df = test$df),
    p.value = test$p_value,
    estimate = c(
      "incidence rate 1" = sum_x$incidence.rate,
      "incidence rate 2" = sum_y$incidence.rate,
      "difference" = test$difference
    ),
    conf.int = c(test$ci_lwr, test$ci_upr),
    null.value = c("difference in incidence rates" = 0),
    alternative = "two.sided",
    method = paste(
      "Two-sample",
      if (on_t) "t-test" else "z-test",
      "for difference in seroincidence rates"
    ),
    data.name = paste("seroincidence estimates")
  )

  attr(result$conf.int, "conf.level") <- coverage
  class(result) <- "htest"

  return(result)
}

#' @export
#' @describeIn compare_seroincidence Compare all pairs of stratified
#'   seroincidence estimates
compare_seroincidence.seroincidence.by <- function(
    x,
    y = NULL,
    coverage = 0.95,
    verbose = FALSE,
    ci_dist = c("t", "normal"),
    ...) {
  ci_dist <- match.arg(ci_dist)

  if (!is.null(y)) {
    cli::cli_warn(
      c(
        paste0(
          "When {.arg x} is a {.cls seroincidence.by} object, ",
          "{.arg y} is ignored."
        ),
        "i" = "Comparisons will be made among all strata in {.arg x}."
      )
    )
  }

  # Get summary of stratified estimates
  sum_x <- summary(x, coverage = coverage, verbose = FALSE)

  # Extract strata information
  strata_vars <- attr(sum_x, "Strata")
  n_strata <- nrow(sum_x)

  if (n_strata < 2) {
    cli::cli_abort(
      c(
        "At least 2 strata are required for comparison.",
        "x" = "Only {n_strata} stratum found in {.arg x}."
      )
    )
  }

  # Create all pairwise comparisons
  comparisons <- list()
  idx <- 1

  # Pre-compute string patterns for column relocation
  strata_patterns_1 <- paste0(strata_vars, ".1")
  strata_patterns_2 <- paste0(strata_vars, ".2")

  for (i in 1:(n_strata - 1)) {
    for (j in (i + 1):n_strata) {
      # Extract data for this pair
      lambda_1 <- sum_x$incidence.rate[i]
      lambda_2 <- sum_x$incidence.rate[j]

      test <- .compare_two_rates(
        lambda_1 = lambda_1,
        lambda_2 = lambda_2,
        se_1 = sum_x$SE[i],
        se_2 = sum_x$SE[j],
        cluster_counts = .reported_cluster_counts(sum_x[i, ], sum_x[j, ]),
        coverage = coverage,
        ci_dist = ci_dist
      )

      # Store comparison results
      comparison <- tibble::tibble(
        Stratum_1 = sum_x$Stratum[i],
        Stratum_2 = sum_x$Stratum[j],
        incidence.rate.1 = lambda_1,
        incidence.rate.2 = lambda_2,
        difference = test$difference,
        SE = test$se,
        statistic = test$statistic,
        df = test$df,
        p.value = test$p_value,
        CI.lwr = test$ci_lwr,
        CI.upr = test$ci_upr
      )

      # Add stratum variables
      for (var in strata_vars) {
        comparison[[paste0(var, ".1")]] <- sum_x[[var]][i]
        comparison[[paste0(var, ".2")]] <- sum_x[[var]][j]
      }

      # Reorder columns to put stratum variables first
      comparison <- comparison |>
        dplyr::relocate(
          tidyselect::starts_with(strata_patterns_1),
          tidyselect::starts_with(strata_patterns_2),
          .before = "incidence.rate.1"
        )

      comparisons[[idx]] <- comparison
      idx <- idx + 1
    }
  }

  # Combine all comparisons
  result <- dplyr::bind_rows(comparisons)

  # Add metadata
  result <- result |>
    structure(
      coverage = coverage,
      strata_vars = strata_vars,
      antigen_isos = attr(sum_x, "antigen_isos"),
      class = c("comparison.seroincidence.by", class(result))
    )

  return(result)
}
