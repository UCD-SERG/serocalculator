# The negative log-likelihood that `src/serocalc.c` computes,
# assembled in R from the independent density and distribution functions.
# This mirrors the structure of `NLLFf()`:
# uncensored observations contribute the density,
# left-censored ones the distribution function at the lower limit,
# right-censored ones its complement at the upper limit,
# each averaged over the posterior draws before the logarithm,
# and a subject whose average is zero contributes nothing at all (#693).
# Measurement noise (`eps > 0`) and the censored branches of biological noise
# need numerical integration in C and have no oracle here.
nll_oracle <- function(lambda, values, ages, curve_params, noise_params) {
  nu <- noise_params$nu
  censored <- values <= noise_params$y.low | values >= noise_params$y.high
  if (nu > 0 && any(censored)) {
    cli::cli_abort("The oracle covers biological noise only when uncensored.")
  }

  one_draw <- function(value, age, y1, alpha, d) {
    prob <- function(y) {
      .prob_time_since_infection(
        y = y, age = age, lambda = lambda, y1 = y1, alpha = alpha, d = d
      )
    }
    if (value <= noise_params$y.low) {
      prob(noise_params$y.low)
    } else if (value >= noise_params$y.high) {
      prob(noise_params$y.high)
    } else if (nu > 0) {
      (prob(value) - prob(value - nu)) / nu
    } else {
      .dens_time_since_infection(
        y = value, age = age, lambda = lambda,
        y1 = y1, alpha = alpha, d = d
      )
    }
  }

  contribution <- function(value, age) {
    draws <- Map(
      f = one_draw,
      curve_params$y1,
      curve_params$alpha,
      curve_params$d,
      MoreArgs = list(value = value, age = age)
    )

    rho <- draws |> unlist() |> mean()
    if (value >= noise_params$y.high) {
      rho <- 1 - rho
    }
    if (rho > 0) -log(rho) else 0
  }

  Map(f = contribution, values, ages) |> unlist() |> sum()
}

oracle_inputs <- function(n_subjects = 30) {
  curve_params <- serocalculator::typhoid_curves_nostrat_100 |>
    dplyr::filter(.data$antigen_iso == "HlyE_IgG") |>
    dplyr::slice_head(n = 25) |>
    dplyr::mutate(alpha = .data$alpha * 365.25, d = .data$r - 1)

  pop_data <- serocalculator::sees_pop_data_pk_100 |>
    dplyr::filter(.data$antigen_iso == "HlyE_IgG") |>
    dplyr::slice_head(n = n_subjects)

  noise_params <- tibble::tibble(
    antigen_iso = "HlyE_IgG",
    nu = 0,
    eps = 0,
    y.low = 1,
    y.high = 5e6
  )

  list(
    curve_params = curve_params,
    pop_data = pop_data,
    noise_params = noise_params
  )
}

# Compare the C engine with the oracle on one set of inputs.
expect_oracle_agreement <- function(lambda, inputs, noise_params = NULL) {
  # not `%||%`, which base R only gained in 4.4 while this package
  # supports 4.1
  if (is.null(noise_params)) {
    noise_params <- inputs$noise_params
  }
  testthat::expect_equal(
    f_dev(
      lambda = lambda,
      csdata = inputs$pop_data,
      lnpars = inputs$curve_params,
      cond = noise_params
    ),
    nll_oracle(
      lambda = lambda,
      values = inputs$pop_data$value,
      ages = inputs$pop_data$age,
      curve_params = inputs$curve_params,
      noise_params = noise_params
    ),
    tolerance = 1e-8,
    info = paste("lambda =", lambda)
  )
}

test_that("f_dev() matches an independent R implementation (#693)", {
  inputs <- oracle_inputs()

  for (lambda in c(0.05, 0.2, 0.5)) {
    expect_oracle_agreement(lambda, inputs)
  }
})

test_that("f_dev() matches the oracle on censored observations", {
  inputs <- oracle_inputs()

  # Limits of detection inside the observed range, so that right censoring
  # is exercised as well as the left censoring the default limits already give
  quartiles <- inputs$pop_data$value |> stats::quantile(c(0.25, 0.75))
  censoring <- inputs$noise_params |>
    dplyr::mutate(y.low = quartiles[[1]], y.high = quartiles[[2]])

  expect_gte(sum(inputs$pop_data$value <= censoring$y.low), 2)
  expect_gte(sum(inputs$pop_data$value >= censoring$y.high), 2)

  expect_oracle_agreement(0.2, inputs, censoring)
})

test_that("f_dev() matches the oracle at the limits of detection", {
  inputs <- oracle_inputs()

  # Values exactly at each limit, where the C code's comparisons are not strict
  at_limits <- inputs
  at_limits$pop_data <- inputs$pop_data |>
    dplyr::slice_head(n = 2) |>
    dplyr::mutate(value = c(inputs$noise_params$y.low, 25))
  limits <- inputs$noise_params |> dplyr::mutate(y.high = 25)

  expect_oracle_agreement(0.2, at_limits, limits)
})

test_that("f_dev() matches the oracle above the curves' peak", {
  inputs <- oracle_inputs()

  # Above every draw's peak the density is zero,
  # so the subject drops out of the likelihood entirely
  above_peak <- inputs
  above_peak$pop_data <- inputs$pop_data |>
    dplyr::slice_head(n = 1) |>
    dplyr::mutate(value = max(inputs$curve_params$y1) * 1.1)

  expect_equal(
    f_dev(
      lambda = 0.2,
      csdata = above_peak$pop_data,
      lnpars = inputs$curve_params,
      cond = inputs$noise_params
    ),
    0
  )
  expect_oracle_agreement(0.2, above_peak)
})

test_that("f_dev() matches the oracle when lambda * age is large (#693)", {
  # `Qa` used to be computed as `1 - Pa`, which rounds to zero once
  # `lambda * age` passes about 37.
  # A left-censored subject then scored a perfect fit instead of a poor one.
  inputs <- oracle_inputs(n_subjects = 1)
  inputs$pop_data <- inputs$pop_data |>
    dplyr::mutate(age = 2, value = inputs$noise_params$y.low / 2)

  for (lambda in c(15, 19, 30)) {
    expect_oracle_agreement(lambda, inputs)
    expect_gt(
      f_dev(
        lambda = lambda,
        csdata = inputs$pop_data,
        lnpars = inputs$curve_params,
        cond = inputs$noise_params
      ),
      1
    )
  }
})

test_that("f_dev() matches the oracle with biological noise", {
  inputs <- oracle_inputs(n_subjects = 5)
  inputs$pop_data <- inputs$pop_data |> dplyr::mutate(value = 30, age = 10)
  with_noise <- inputs$noise_params |> dplyr::mutate(nu = 0.5)

  expect_oracle_agreement(0.2, inputs, with_noise)
})

test_that("the oracle's density and distribution function agree", {
  # A check of the oracle itself, independent of the C code
  y1 <- 1000
  alpha <- 0.02
  d <- 0.5
  age <- 10
  lambda <- 0.2
  y_at_age <- y1 / (1 + d * y1^d * alpha * age)^(1 / d)
  prob <- function(y) {
    .prob_time_since_infection(
      y = y, age = age, lambda = lambda, y1 = y1, alpha = alpha, d = d
    )
  }
  density <- function(grid) {
    vapply(
      grid,
      FUN = .dens_time_since_infection,
      FUN.VALUE = numeric(1),
      age = age, lambda = lambda, y1 = y1, alpha = alpha, d = d
    )
  }

  # Anchors that fix the distribution function in absolute terms:
  # below the curve's current value the only way to be there is to
  # have never seroconverted, and the peak is reached with certainty
  expect_equal(prob(y_at_age), exp(-lambda * age))
  expect_equal(prob(0), exp(-lambda * age))
  expect_equal(prob(y1), 1)
  expect_equal(prob(y1 * 2), 1)
  expect_equal(prob(-1), 0)

  # The density carries all of the probability that is not at that point mass
  expect_equal(
    stats::integrate(density, lower = y_at_age, upper = y1)$value,
    1 - exp(-lambda * age),
    tolerance = 1e-6
  )
  expect_equal(density(y_at_age / 2), 0)
  expect_equal(density(y1 * 2), 0)

  for (y in c(y_at_age * 1.5, y_at_age * 5, y1 * 0.9)) {
    expect_equal(
      stats::integrate(density, lower = y_at_age, upper = y)$value,
      prob(y) - prob(y_at_age),
      tolerance = 1e-6,
      info = paste("y =", y)
    )
  }
})
