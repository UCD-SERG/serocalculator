fit_clustered <- function(pop_data, cluster_var) {
  est_seroincidence(
    pop_data = pop_data,
    sr_params = serocalculator::typhoid_curves_nostrat_100,
    noise_params = serocalculator::example_noise_params_pk,
    antigen_isos = c("HlyE_IgG", "HlyE_IgA"),
    cluster_var = cluster_var
  )
}

ci_half_width <- function(x) log(x$CI.upr / x$CI.lwr) / 2

# for the tests where the few-cluster warning is not what is under test
sum_quiet <- function(...) {
  suppressWarnings(summary(...), classes = "few_clusters")
}

test_that("cluster-robust intervals use t with G - 1 df by default (#697)", {
  est <- fit_clustered(sees_pop_data_pk_100, cluster_var = "cluster")
  n_clusters <- length(unique(sees_pop_data_pk_100$cluster))

  sum_t <- sum_quiet(est, verbose = FALSE)
  sum_normal <- sum_quiet(est, verbose = FALSE, ci_dist = "normal")
  se_log <- sum_t$SE / sum_t$incidence.rate

  expect_equal(sum_t$n_clusters, n_clusters)
  expect_equal(ci_half_width(sum_t), qt(.975, n_clusters - 1) * se_log)
  expect_equal(ci_half_width(sum_normal), qnorm(.975) * se_log)
  # only the interval depends on `ci_dist`
  expect_equal(
    sum_t |> dplyr::select(-c("CI.lwr", "CI.upr")),
    sum_normal |> dplyr::select(-c("CI.lwr", "CI.upr"))
  )
})

test_that("coverage sets the t critical value", {
  est <- fit_clustered(sees_pop_data_pk_100, cluster_var = "cluster")
  sum_80 <- sum_quiet(est, verbose = FALSE, coverage = .8)
  expect_equal(
    ci_half_width(sum_80),
    qt(.9, sum_80$n_clusters - 1) * sum_80$SE / sum_80$incidence.rate
  )
})

test_that("a degenerate cluster variable removes the whole interval", {
  # One cluster in any dimension leaves the multi-way variance without a
  # between-cluster contrast in that dimension, so the summary reports no
  # standard error rather than an interval the data cannot support.
  # Whether dropping that dimension instead would be better is #717.
  one_level <- sees_pop_data_pk_100 |> dplyr::mutate(country = "Pakistan")
  est <- fit_clustered(one_level, cluster_var = c("cluster", "country"))

  summarized <- sum_quiet(est, verbose = FALSE)

  expect_equal(summarized$n_clusters, 1L)
  expect_true(is.na(summarized$SE))
  expect_true(is.na(summarized$CI.lwr))
  expect_true(is.na(summarized$CI.upr))
})

test_that("multi-way clustering uses the smallest number of clusters", {
  est <- fit_clustered(
    sees_pop_data_pk_100,
    cluster_var = c("cluster", "catchment")
  )
  sum_multi <- sum_quiet(est, verbose = FALSE)
  expect_equal(
    sum_multi$n_clusters,
    length(unique(sees_pop_data_pk_100$catchment))
  )
})

test_that("intervals without clustering are unchanged by `ci_dist`", {
  est <- fit_clustered(sees_pop_data_pk_100, cluster_var = NULL)
  sum_t <- summary(est, verbose = FALSE)
  expect_equal(sum_t, summary(est, verbose = FALSE, ci_dist = "normal"))
  expect_equal(
    ci_half_width(sum_t),
    qnorm(.975) * sum_t$SE / sum_t$incidence.rate
  )
  expect_false("n_clusters" %in% names(sum_t))
})

test_that("few clusters warn whether or not the summary is verbose", {
  est <- fit_clustered(sees_pop_data_pk_100, cluster_var = "cluster")
  expect_warning(summary(est), class = "few_clusters")
  expect_warning(summary(est, verbose = FALSE), class = "few_clusters")
  expect_warning(
    .warn_few_clusters(c(cluster = 29L)),
    "29 clusters of cluster"
  )
  expect_no_warning(.warn_few_clusters(c(cluster = 30L)))
})

test_that("the few-cluster warning names the limiting variable", {
  expect_warning(
    .warn_few_clusters(c(village = 5L, household = 40L)),
    "5 clusters of village"
  )
  expect_warning(
    .warn_few_clusters(c(country = 1L, village = 5L)),
    "but country has 1"
  )
})

test_that("a single cluster always warns and reports no SE or interval", {
  one_cluster <- sees_pop_data_pk_100 |> dplyr::mutate(cluster = "a")
  est <- fit_clustered(one_cluster, cluster_var = "cluster")
  for (dist in c("t", "normal")) {
    expect_warning(
      sum_one <- summary(est, verbose = FALSE, ci_dist = dist),
      class = "few_clusters"
    )
    expect_equal(sum_one$n_clusters, 1L)
    expect_true(is.na(sum_one$SE))
    expect_true(is.na(sum_one$CI.lwr))
    expect_true(is.na(sum_one$CI.upr))
  }
})

test_that("a variance floored to the model-based one uses normal quantiles", {
  # `floor_to_standard` replaces the sandwich with the model-based variance,
  # which has no few-cluster imprecision to correct.
  one_cluster <- sees_pop_data_pk_100 |> dplyr::mutate(cluster = "a")
  est <- fit_clustered(one_cluster, cluster_var = "cluster")
  expect_warning(
    sum_floored <- summary(est, verbose = FALSE, floor_to_standard = TRUE),
    class = "few_clusters"
  )
  se_log <- sum_floored$SE / sum_floored$incidence.rate
  expect_equal(se_log, sqrt(1 / est$hessian) |> as.vector())
  expect_equal(ci_half_width(sum_floored), qnorm(.975) * se_log)
})

test_that("asking for the floor does not switch quantiles on its own", {
  # the cluster-robust variance here exceeds the model-based one, so the
  # floor is requested but not applied, and the interval stays on t
  est <- fit_clustered(sees_pop_data_pk_100, cluster_var = "cluster")
  sum_floor_asked <- sum_quiet(est, verbose = FALSE, floor_to_standard = TRUE)
  decomp <- attr(sum_floor_asked, "cluster_decomp")
  expect_false(decomp$floor_applied)
  expect_equal(
    ci_half_width(sum_floor_asked),
    qt(.975, sum_floor_asked$n_clusters - 1) *
      sum_floor_asked$SE / sum_floor_asked$incidence.rate
  )
})

test_that("a single cluster's decomposition agrees with the reported SE", {
  one_cluster <- sees_pop_data_pk_100 |> dplyr::mutate(cluster = "a")
  est <- fit_clustered(one_cluster, cluster_var = "cluster")
  sum_one <- sum_quiet(est, verbose = FALSE)
  expect_true(is.na(attr(sum_one, "cluster_decomp")$robust_final))
})

test_that("stratified summaries use each stratum's own number of clusters", {
  est <- suppressWarnings(est_seroincidence_by(
    strata = "catchment",
    pop_data = sees_pop_data_pk_100,
    sr_params = serocalculator::typhoid_curves_nostrat_100,
    noise_params = serocalculator::example_noise_params_pk,
    antigen_isos = c("HlyE_IgG", "HlyE_IgA"),
    cluster_var = "cluster"
  ))
  sum_t <- sum_quiet(est)
  expected <- sees_pop_data_pk_100 |>
    dplyr::summarize(
      .by = "catchment",
      n_clusters = dplyr::n_distinct(.data$cluster)
    )
  expect_equal(
    sum_t$n_clusters,
    expected$n_clusters[match(sum_t$catchment, expected$catchment)]
  )
  se_log <- sum_t$SE / sum_t$incidence.rate
  expect_equal(ci_half_width(sum_t), qt(.975, sum_t$n_clusters - 1) * se_log)

  sum_normal <- sum_quiet(est, ci_dist = "normal")
  expect_equal(ci_half_width(sum_normal), qnorm(.975) * se_log)

  # strata are where clusters get few, and this method is not verbose
  # by default, so the warning must not be gated on `verbose`;
  # it is raised once per stratum
  expect_length(
    testthat::capture_warnings(summary(est)) |>
      grep(pattern = "cluster-robust standard error", value = TRUE),
    nrow(sum_t)
  )
})
