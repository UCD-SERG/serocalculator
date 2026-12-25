test_that("a misspelled argument is reported", {
  # `n_cores` is the misspelling of `num_cores` that led our own examples
  # to use every core but one
  .warn_unused_sim_args(c("curve_params", "n_cores"), sim_pop_data) |>
    expect_warning(class = "unused_sim_args", regexp = "n_cores")

  .warn_unused_sim_args("n_cores", sim_pop_data_2) |>
    expect_warning(class = "unused_sim_args")
})

test_that("abbreviations of `lambda` and `n_samples` are reported", {
  # `sim_pop_data_multi()` supplies both, so an abbreviation cannot match them
  for (arg_name in c("lamb", "n_sample")) {
    .warn_unused_sim_args(arg_name, sim_pop_data) |>
      expect_warning(class = "unused_sim_args", regexp = arg_name)
  }
})

test_that("recognized, abbreviated and unnamed arguments are not reported", {
  c("curve_params", "noise_limits", "renew", "") |>
    .warn_unused_sim_args(sim_pop_data) |>
    expect_no_warning()

  character() |>
    .warn_unused_sim_args(sim_pop_data) |>
    expect_no_warning()
})

test_that("arguments of a custom simulation function are not checked", {
  .warn_unused_sim_args("n_cores", function(...) NULL) |>
    expect_no_warning()
})

test_that("`sim_pop_data_multi()` reports a misspelled argument", {
  sim_pop_data_multi(
    curve_params = typhoid_curves_nostrat_100,
    lambdas = 0.2,
    sample_sizes = 5,
    age_range = c(0, 10),
    antigen_isos = c("HlyE_IgA", "HlyE_IgG"),
    format = "long",
    nclus = 1,
    num_cores = 1,
    noise_limits = rbind(
      HlyE_IgA = c(min = 0, max = 0.5),
      HlyE_IgG = c(min = 0, max = 0.5)
    ),
    n_cores = 4
  ) |>
    expect_warning(class = "unused_sim_args", regexp = "n_cores")
})
