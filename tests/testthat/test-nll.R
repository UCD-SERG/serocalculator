# The negative log-likelihood that `src/serocalc.c` computes, assembled in R
# from the independent density and distribution functions, for the no-noise
# case (`nu = 0`, `eps = 0`).
# This mirrors the structure of `NLLFf()`: uncensored observations
# contribute the density, left-censored ones the distribution function at the
# lower limit, right-censored ones its complement at the upper limit, each
# averaged over the posterior draws before the logarithm (#693).
nll_oracle <- function(lambda, values, ages, curve_params, noise_params) {
  one_draw <- function(value, age, y1, alpha, d) {
    if (value <= noise_params$y.low) {
      .prob_time_since_infection(
        y = noise_params$y.low, age = age, lambda = lambda,
        y1 = y1, alpha = alpha, d = d
      )
    } else if (value >= noise_params$y.high) {
      .prob_time_since_infection(
        y = noise_params$y.high, age = age, lambda = lambda,
        y1 = y1, alpha = alpha, d = d
      )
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

oracle_inputs <- function() {
  curve_params <- serocalculator::typhoid_curves_nostrat_100 |>
    dplyr::filter(.data$antigen_iso == "HlyE_IgG") |>
    dplyr::slice_head(n = 25) |>
    dplyr::mutate(alpha = .data$alpha * 365.25, d = .data$r - 1)

  pop_data <- serocalculator::sees_pop_data_pk_100 |>
    dplyr::filter(.data$antigen_iso == "HlyE_IgG") |>
    dplyr::slice_head(n = 30)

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

test_that("f_dev() matches an independent R implementation (#693)", {
  inputs <- oracle_inputs()

  for (lambda in c(0.05, 0.2, 0.5)) {
    expect_equal(
      f_dev(
        lambda = lambda,
        csdata = inputs$pop_data,
        lnpars = inputs$curve_params,
        cond = inputs$noise_params
      ),
      nll_oracle(
        lambda = lambda,
        values = inputs$pop_data$value,
        ages = inputs$pop_data$age,
        curve_params = inputs$curve_params,
        noise_params = inputs$noise_params
      ),
      tolerance = 1e-8,
      info = paste("lambda =", lambda)
    )
  }
})

test_that("censored observations reach the C code's censoring branches", {
  inputs <- oracle_inputs()

  # Limits of detection inside the observed range, so that both censoring
  # branches are exercised rather than only the uncensored one
  quartiles <- inputs$pop_data$value |> stats::quantile(c(0.25, 0.75))
  censoring <- inputs$noise_params |>
    dplyr::mutate(y.low = quartiles[[1]], y.high = quartiles[[2]])

  expect_true(any(inputs$pop_data$value <= censoring$y.low))
  expect_true(any(inputs$pop_data$value >= censoring$y.high))

  expect_equal(
    f_dev(
      lambda = 0.2,
      csdata = inputs$pop_data,
      lnpars = inputs$curve_params,
      cond = censoring
    ),
    nll_oracle(
      lambda = 0.2,
      values = inputs$pop_data$value,
      ages = inputs$pop_data$age,
      curve_params = inputs$curve_params,
      noise_params = censoring
    ),
    tolerance = 1e-8
  )
})

test_that("the oracle's density integrates to its distribution function", {
  # A check of the oracle itself, independent of the C code
  y1 <- 1000
  alpha <- 0.02
  d <- 0.5
  age <- 10
  lambda <- 0.2
  y_at_age <- y1 / (1 + d * y1^d * alpha * age)^(1 / d)

  for (y in c(y_at_age * 1.5, y_at_age * 5, y1 * 0.9)) {
    integral <- stats::integrate(
      f = function(grid) {
        vapply(
          grid,
          FUN = .dens_time_since_infection,
          FUN.VALUE = numeric(1),
          age = age, lambda = lambda, y1 = y1, alpha = alpha, d = d
        )
      },
      lower = y_at_age,
      upper = y
    )$value

    probability <-
      .prob_time_since_infection(
        y = y, age = age, lambda = lambda, y1 = y1, alpha = alpha, d = d
      ) -
      .prob_time_since_infection(
        y = y_at_age, age = age, lambda = lambda,
        y1 = y1, alpha = alpha, d = d
      )

    expect_equal(
      integral,
      probability,
      tolerance = 1e-6,
      info = paste("y =", y)
    )
  }
})
