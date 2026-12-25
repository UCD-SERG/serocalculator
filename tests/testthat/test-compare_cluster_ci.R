fit_for_comparison <- function(pop_data, cluster_var = NULL) {
  est_seroincidence(
    pop_data = pop_data,
    sr_params = serocalculator::typhoid_curves_nostrat_100,
    noise_params = serocalculator::example_noise_params_pk,
    antigen_isos = "HlyE_IgG",
    cluster_var = cluster_var
  )
}

# Two independent halves, split by participant.
# `drop_clusters` removes whole clusters from the second half, so that the two
# sides have different cluster counts and the smaller one is identifiable.
halves <- function(pop_data, drop_clusters = 0) {
  ids <- unique(pop_data$id)
  split_at <- ids[seq_len(floor(length(ids) / 2))]
  second <- pop_data |> dplyr::filter(!.data$id %in% split_at)
  if (drop_clusters > 0) {
    dropped <- unique(second$cluster)[seq_len(drop_clusters)]
    second <- second |> dplyr::filter(!.data$cluster %in% dropped)
  }
  list(pop_data |> dplyr::filter(.data$id %in% split_at), second)
}

compare_quiet <- function(...) {
  suppressWarnings(compare_seroincidence(...), classes = "few_clusters")
}

test_that("a clustered comparison uses t, not z (#711)", {
  # the second half keeps three fewer clusters than the first
  parts <- halves(sees_pop_data_pk_100, drop_clusters = 3)
  est_1 <- fit_for_comparison(parts[[1]], cluster_var = "cluster")
  est_2 <- fit_for_comparison(parts[[2]], cluster_var = "cluster")

  on_t <- compare_quiet(est_1, est_2)
  on_z <- compare_quiet(est_1, est_2, ci_dist = "normal")

  clusters_1 <- length(unique(parts[[1]]$cluster))
  clusters_2 <- length(unique(parts[[2]]$cluster))
  fewest <- min(clusters_1, clusters_2)

  expect_lt(clusters_2, clusters_1)
  expect_named(on_t$statistic, "t")
  expect_named(on_z$statistic, "z")
  expect_equal(on_t$parameter[["df"]], fewest - 1)
  expect_null(on_z$parameter)
  expect_match(on_t$method, "t-test")
  expect_match(on_z$method, "z-test")

  # the statistic does not change; only what it is compared against does
  expect_equal(on_t$statistic[["t"]], on_z$statistic[["z"]])
  expect_gt(on_t$p.value, on_z$p.value)
  expect_gt(diff(on_t$conf.int), diff(on_z$conf.int))

  # and the interval and p-value are the t ones exactly
  statistic <- on_t$statistic[["t"]]
  se_diff <- on_t$estimate[["difference"]] / statistic
  expect_equal(on_t$p.value, 2 * pt(-abs(statistic), df = fewest - 1))
  expect_equal(diff(on_t$conf.int) / 2, qt(.975, df = fewest - 1) * se_diff)
})

test_that("multi-way clustering uses the fewest clusters of either fit", {
  parts <- halves(sees_pop_data_pk_100)
  est_1 <- fit_for_comparison(
    parts[[1]],
    cluster_var = c("cluster", "catchment")
  )
  est_2 <- fit_for_comparison(parts[[2]], cluster_var = "cluster")

  multi <- compare_quiet(est_1, est_2)

  expect_equal(
    multi$parameter[["df"]],
    length(unique(parts[[1]]$catchment)) - 1
  )
})

test_that("an unclustered comparison is unchanged by `ci_dist` (#711)", {
  parts <- halves(sees_pop_data_pk_100)
  est_1 <- fit_for_comparison(parts[[1]])
  est_2 <- fit_for_comparison(parts[[2]])

  on_default <- compare_seroincidence(est_1, est_2)

  expect_equal(
    on_default,
    compare_seroincidence(est_1, est_2, ci_dist = "normal")
  )
  expect_named(on_default$statistic, "z")
  expect_null(on_default$parameter)
})

test_that("one clustered side is enough to use t (#711)", {
  parts <- halves(sees_pop_data_pk_100)
  est_clustered <- fit_for_comparison(parts[[1]], cluster_var = "cluster")
  est_plain <- fit_for_comparison(parts[[2]])

  mixed <- compare_quiet(est_clustered, est_plain)

  expect_named(mixed$statistic, "t")
  expect_equal(
    mixed$parameter[["df"]],
    length(unique(parts[[1]]$cluster)) - 1
  )
})

test_that("a stratified comparison reports its degrees of freedom (#711)", {
  # the strata are not in the curve or noise parameters, which warns
  est_by <- suppressWarnings(
    est_seroincidence_by(
      strata = "catchment",
      pop_data = sees_pop_data_pk_100,
      sr_params = serocalculator::typhoid_curves_nostrat_100,
      noise_params = serocalculator::example_noise_params_pk,
      antigen_isos = "HlyE_IgG",
      cluster_var = "cluster"
    )
  )

  comparisons <- compare_quiet(est_by)
  on_z <- compare_quiet(est_by, ci_dist = "normal")
  clusters <- summary(est_by, verbose = FALSE) |>
    suppressWarnings(classes = "few_clusters")

  expect_true("df" %in% names(comparisons))
  expect_equal(
    comparisons$df[1],
    min(clusters$n_clusters[1:2]) - 1
  )
  expect_equal(
    comparisons$p.value[1],
    2 * pt(-abs(comparisons$statistic[1]), df = comparisons$df[1])
  )

  # `ci_dist` reaches the stratified method too
  expect_true(all(is.na(on_z$df)))
  expect_equal(
    on_z$p.value[1],
    2 * pnorm(-abs(on_z$statistic[1]))
  )
  expect_gt(comparisons$p.value[1], on_z$p.value[1])
  expect_gt(
    comparisons$CI.upr[1] - comparisons$CI.lwr[1],
    on_z$CI.upr[1] - on_z$CI.lwr[1]
  )
})

test_that("an unclustered stratified comparison has no degrees of freedom", {
  est_by <- suppressWarnings(
    est_seroincidence_by(
      strata = "catchment",
      pop_data = sees_pop_data_pk_100,
      sr_params = serocalculator::typhoid_curves_nostrat_100,
      noise_params = serocalculator::example_noise_params_pk,
      antigen_isos = "HlyE_IgG"
    )
  )

  comparisons <- compare_seroincidence(est_by)

  expect_true(all(is.na(comparisons$df)))
  expect_equal(
    comparisons$p.value,
    2 * pnorm(-abs(comparisons$statistic))
  )
})

test_that("a single cluster gives no comparison (#711)", {
  one_cluster <- sees_pop_data_pk_100 |>
    dplyr::mutate(cluster = "only one")
  parts <- halves(one_cluster)
  est_1 <- fit_for_comparison(parts[[1]], cluster_var = "cluster")
  est_2 <- fit_for_comparison(parts[[2]], cluster_var = "cluster")

  single <- compare_quiet(est_1, est_2)

  expect_named(single$statistic, "t")
  expect_equal(single$parameter[["df"]], 0)
  expect_true(is.na(single$p.value))
  expect_true(all(is.na(single$conf.int)))
})

test_that(".comparison_df() takes the smallest cluster count (#711)", {
  expect_null(.comparison_df(integer(0), "t"))
  expect_null(.comparison_df(c(10L, 40L), "normal"))
  expect_equal(.comparison_df(c(10L, 40L), "t"), 9)
  expect_equal(.comparison_df(1L, "t"), 0)
})
