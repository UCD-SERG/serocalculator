test_that("log_likelihood() rejects arguments it would discard (#669)", {
  args <- list(
    pop_data = sees_pop_data_pk_100,
    curve_params = typhoid_curves_nostrat_100,
    noise_params = example_noise_params_pk,
    antigen_isos = c("HlyE_IgG", "HlyE_IgA"),
    lambda = 0.1
  )

  expect_error(
    do.call(log_likelihood, c(args, list(n_t_step = 50))),
    class = "unused_loglik_args"
  )
})

test_that("an unnamed argument in `...` is rejected too (#669)", {
  # `log_likelihood()` fills its own formals positionally first, so this is
  # reachable only once every formal is matched
  expect_error(.check_loglik_dots(50), class = "unused_loglik_args")
  expect_error(.check_loglik_dots(id_var = "id", 50), "without a name")
  expect_no_error(.check_loglik_dots(id_var = "id", n_t_steps = 50))
  expect_no_error(.check_loglik_dots())

  # `cli` counts the length of the preceding expression, not its value, so
  # the plural needs `cli::qty()` around a count that is already a scalar
  expect_error(.check_loglik_dots(50), "1 argument was passed")
  expect_error(.check_loglik_dots(50, 60), "2 arguments were passed")
})

test_that("`...` that `f_dev_joint()` accepts still get through (#669)", {
  # `est_seroincidence()` routes `id_var` to the likelihood on every fit,
  # composite ones included, where it has no effect
  expect_no_error(
    log_likelihood(
      pop_data = sees_pop_data_pk_100,
      curve_params = typhoid_curves_nostrat_100,
      noise_params = example_noise_params_pk,
      antigen_isos = c("HlyE_IgG", "HlyE_IgA"),
      lambda = 0.1,
      id_var = "index_id"
    )
  )
})

test_that("a misspelled argument to est_seroincidence() is not silent (#669)", {
  expect_error(
    est_seroincidence(
      pop_data = sees_pop_data_pk_100,
      sr_params = typhoid_curves_nostrat_100,
      noise_params = example_noise_params_pk,
      antigen_isos = c("HlyE_IgG", "HlyE_IgA"),
      n_t_step = 50
    ),
    class = "unused_loglik_args"
  )
})
