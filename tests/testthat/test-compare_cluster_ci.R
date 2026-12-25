fit_for_comparison <- function(pop_data, cluster_var = NULL) {
  est_seroincidence(
    pop_data = pop_data,
    sr_params = serocalculator::typhoid_curves_nostrat_100,
    noise_params = serocalculator::example_noise_params_pk,
    antigen_isos = "HlyE_IgG",
    cluster_var = cluster_var
  )
}

halves <- function(pop_data) {
  ids <- unique(pop_data$id)
  split_at <- ids[seq_len(floor(length(ids) / 2))]
  list(
    pop_data |> dplyr::filter(.data$id %in% split_at),
    pop_data |> dplyr::filter(!.data$id %in% split_at)
  )
}

compare_quiet <- function(...) {
  suppressWarnings(compare_seroincidence(...), classes = "few_clusters")
}

test_that("a clustered comparison uses t, not z (#711)", {
  parts <- halves(sees_pop_data_pk_100)
  est_1 <- fit_for_comparison(parts[[1]], cluster_var = "cluster")
  est_2 <- fit_for_comparison(parts[[2]], cluster_var = "cluster")

  on_t <- compare_quiet(est_1, est_2)
  on_z <- compare_quiet(est_1, est_2, ci_dist = "normal")

  clusters_1 <- length(unique(parts[[1]]$cluster))
  clusters_2 <- length(unique(parts[[2]]$cluster))

  expect_named(on_t$statistic, "t")
  expect_named(on_z$statistic, "z")
  expect_equal(on_t$parameter[["df"]], min(clusters_1, clusters_2) - 1)
  expect_null(on_z$parameter)
  expect_match(on_t$method, "t-test")
  expect_match(on_z$method, "z-test")

  # the statistic does not change; only what it is compared against does
  expect_equal(on_t$statistic[["t"]], on_z$statistic[["z"]])
  expect_gt(on_t$p.value, on_z$p.value)
  expect_gt(diff(on_t$conf.int), diff(on_z$conf.int))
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
  clusters <- summary(est_by, verbose = FALSE) |>
    suppressWarnings(classes = "few_clusters")

  expect_true("df" %in% names(comparisons))
  expect_equal(
    comparisons$df[1],
    min(clusters$n_clusters[1:2]) - 1
  )
  expect_equal(
    comparisons$p.value[1],
    2 * pt(-abs(comparisons$z.statistic[1]), df = comparisons$df[1])
  )
})

test_that("a single cluster gives no comparison (#711)", {
  one_cluster <- sees_pop_data_pk_100 |>
    dplyr::mutate(cluster = "only one")
  parts <- halves(one_cluster)
  est_1 <- fit_for_comparison(parts[[1]], cluster_var = "cluster")
  est_2 <- fit_for_comparison(parts[[2]], cluster_var = "cluster")

  single <- compare_quiet(est_1, est_2)

  expect_true(is.na(single$p.value))
  expect_true(all(is.na(single$conf.int)))
})

test_that(".comparison_df() takes the smallest cluster count (#711)", {
  expect_null(.comparison_df(integer(0), "t"))
  expect_null(.comparison_df(c(10L, 40L), "normal"))
  expect_equal(.comparison_df(c(10L, 40L), "t"), 9)
  expect_equal(.comparison_df(1L, "t"), 0)
})
