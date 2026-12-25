#' Degrees of freedom for a comparison of two incidence rates
#'
#' @details
#' Cameron and Miller (2015), section VI, recommends the t distribution on
#' (number of clusters - 1) degrees of freedom for a single cluster-robust
#' estimate, and describes a Satterthwaite-style combination for the
#' difference of two means (section VI.D.2).
#' This function takes the simpler and more conservative of the two for a
#' difference of two fits: the smaller of their cluster counts, less one.
#' Satterthwaite would usually give more degrees of freedom, so a narrower
#' interval, and it is not implemented here.
#' When only one of the two fits is clustered,
#' that fit's cluster count sets the degrees of freedom,
#' because it is the side whose variance is imprecise.
#'
#' @param cluster_counts cluster counts of the fits whose standard errors are
#' cluster-robust, which may be none of them
#' @param ci_dist `"t"` or `"normal"`
#'
#' @return
#' `NULL` when normal quantiles apply,
#' otherwise an [integer] scalar, which is 0 when a fit has a single cluster
#' @keywords internal
#' @noRd
.comparison_df <- function(cluster_counts, ci_dist) {
  if (ci_dist == "normal" || length(cluster_counts) == 0) {
    return(NULL)
  }

  min(cluster_counts) - 1L
}

#' Compare two incidence rates
#'
#' @description
#' The difference of two independent maximum-likelihood estimates,
#' with its standard error, test statistic, p-value and confidence interval.
#' Shared by [compare_seroincidence()]'s methods,
#' so that a single estimate and a pair of strata are tested the same way.
#'
#' @param lambda_1,lambda_2 the two incidence rates
#' @param se_1,se_2 their standard errors
#' @param cluster_counts cluster counts of whichever of the two fits have
#' cluster-robust standard errors; see [.comparison_df()]
#' @param coverage desired confidence interval coverage probability
#' @param ci_dist `"t"` or `"normal"`
#'
#' @return
#' a named [list] with the difference, its standard error, the statistic,
#' the degrees of freedom (`NA` when normal quantiles apply),
#' the p-value and the interval's bounds
#' @keywords internal
#' @noRd
.compare_two_rates <- function(lambda_1,
                               lambda_2,
                               se_1,
                               se_2,
                               cluster_counts,
                               coverage,
                               ci_dist) {
  difference <- lambda_1 - lambda_2
  se_diff <- sqrt(se_1^2 + se_2^2)
  statistic <- difference / se_diff
  upper_prob <- 1 - (1 - coverage) / 2

  df <- .comparison_df(cluster_counts, ci_dist)

  if (is.null(df)) {
    p_value <- 2 * stats::pnorm(-abs(statistic))
    critical_value <- stats::qnorm(upper_prob)
  } else if (df < 1) {
    # A single cluster's scores sum to zero at the estimate, so its
    # cluster-robust variance measures no variation between clusters
    p_value <- NA_real_
    critical_value <- NA_real_
  } else {
    p_value <- 2 * stats::pt(-abs(statistic), df = df)
    critical_value <- stats::qt(upper_prob, df = df)
  }

  list(
    difference = difference,
    se = se_diff,
    statistic = statistic,
    df = if (is.null(df)) NA_integer_ else df,
    p_value = p_value,
    ci_lwr = difference - critical_value * se_diff,
    ci_upr = difference + critical_value * se_diff
  )
}

#' Cluster counts reported by a seroincidence summary
#'
#' @param ... one or more summaries from [summary.seroincidence()] or rows of
#' one from [summary.seroincidence.by()]
#'
#' @return
#' an [integer] vector, empty when none of them reports a cluster-robust
#' standard error.
#' [summary.seroincidence()] includes `n_clusters` only in that case,
#' so its absence is what marks a model-based standard error here.
#' @keywords internal
#' @noRd
.reported_cluster_counts <- function(...) {
  list(...) |>
    lapply(FUN = function(summary_row) summary_row[["n_clusters"]]) |>
    unlist() |>
    as.integer()
}
