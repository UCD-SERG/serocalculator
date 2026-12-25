#' Count the clusters of each cluster variable
#'
#' @param fit a `seroincidence` object from [est_seroincidence()]
#' @param cluster_var name(s) of the cluster variable(s) in the data
#'
#' @return
#' an [integer] vector of cluster counts, named by cluster variable.
#' Counted from the rows that [est_seroincidence()] kept,
#' which are the rows the cluster-robust variance is computed from.
#' @keywords internal
#' @noRd
.count_clusters <- function(fit, cluster_var) {
  pop_data_combined <- do.call(rbind, attr(fit, "pop_data"))
  cluster_var |>
    vapply(
      FUN = function(var) length(unique(pop_data_combined[[var]])),
      FUN.VALUE = integer(1)
    )
}

#' Critical value for a seroincidence confidence interval
#'
#' @param coverage desired confidence interval coverage probability
#' @param n_clusters smallest number of clusters across the cluster variables,
#' or `NULL` if the variance is not cluster-robust
#' @param ci_dist `"t"` or `"normal"`; ignored if `n_clusters` is `NULL`
#'
#' @return a [numeric] scalar;
#' `NA` when a cluster-robust variance comes from a single cluster,
#' whatever `ci_dist` asks for,
#' because that variance measures no variation between clusters
#' @keywords internal
#' @noRd
.ci_critical_value <- function(coverage, n_clusters, ci_dist) {
  upper_prob <- 1 - (1 - coverage) / 2

  if (is.null(n_clusters)) {
    return(stats::qnorm(upper_prob))
  }

  if (n_clusters < 2) {
    return(NA_real_)
  }

  if (ci_dist == "normal") {
    return(stats::qnorm(upper_prob))
  }

  stats::qt(upper_prob, df = n_clusters - 1)
}

#' Warn when there are too few clusters for a cluster-robust standard error
#'
#' @details
#' Both warnings fire whether or not `verbose` is `TRUE`:
#' a standard error that is too small is not a progress message,
#' and `summary.seroincidence.by()`,
#' where strata make clusters fewest, defaults to `verbose = FALSE`.
#'
#' @param cluster_counts cluster counts by variable, from [.count_clusters()]
#' @param threshold number of clusters below which to warn
#'
#' @return `NULL`, invisibly
#' @keywords internal
#' @noRd
.warn_few_clusters <- function(cluster_counts, threshold = 30L) {
  n_clusters <- min(cluster_counts)
  fewest <- names(cluster_counts)[which.min(cluster_counts)]

  if (n_clusters < 2) {
    .warn_single_cluster(n_clusters = n_clusters, fewest = fewest)
  } else if (n_clusters < threshold) {
    .warn_cluster_count(
      n_clusters = n_clusters,
      fewest = fewest,
      threshold = threshold
    )
  }
  invisible(NULL)
}

#' Warn that a cluster-robust variance has only one cluster
#'
#' @param n_clusters number of clusters
#' @param fewest name of the cluster variable with the fewest clusters
#'
#' @return `NULL`, invisibly
#' @keywords internal
#' @noRd
.warn_single_cluster <- function(n_clusters, fewest) {
  cli::cli_warn(
    c(
      "Cluster-robust standard errors need at least 2 clusters,
      but {.field {fewest}} has {n_clusters}.",
      "x" = "A single cluster's scores sum to zero at the estimate,
      so this variance measures nothing;
      the reported standard error is {.val {NA}}
      unless {.arg floor_to_standard} replaced it.",
      "i" = "Choose a cluster variable with more clusters,
      or omit {.arg cluster_var}."
    ),
    class = "few_clusters"
  )
  invisible(NULL)
}

#' Warn that a cluster-robust variance rests on few clusters
#'
#' @inheritParams .warn_single_cluster
#' @param threshold number of clusters below which this warning is raised
#'
#' @return `NULL`, invisibly
#' @keywords internal
#' @noRd
.warn_cluster_count <- function(n_clusters, fewest, threshold) {
  cli::cli_warn(
    c(
      "The cluster-robust standard error is based on only
      {n_clusters} cluster{?s} of {.field {fewest}}.",
      "i" = "With fewer than {threshold} clusters it is imprecise,
      and tends to be too small.",
      "i" = "The default {.code ci_dist = \"t\"} widens the confidence
      interval to allow for that, and {.fun compare_seroincidence} widens
      its interval and p-value the same way."
    ),
    class = "few_clusters"
  )
  invisible(NULL)
}
