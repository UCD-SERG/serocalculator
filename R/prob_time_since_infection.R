#' Distribution function of an antibody level under the implemented model
#'
#' @description
#' An R implementation of the no-noise distribution function that
#' `src/serocalc.c`'s `prbF()` computes (equation 8 of Teunis et al. 2020),
#' for one antibody level and one set of decay-curve parameters.
#'
#' @details
#' This is the counterpart of `.dens_time_since_infection()` that the
#' likelihood uses for censored observations:
#' at the lower limit of detection it gives the probability of a level at or
#' below it, and at the upper limit its complement gives the probability of a
#' level at or above it.
#'
#' The mass `exp(-lambda * age)` on never having seroconverted sits at 0,
#' so every non-negative level carries at least that much probability.
#'
#' Like `.dens_time_since_infection()`, this exists to check the C code
#' against (#693) and is not used by the likelihood.
#'
#' @inheritParams .dens_time_since_infection
#'
#' @return a [numeric] scalar: the probability of a level at or below `y`
#' @keywords internal
#' @noRd
.prob_time_since_infection <- function(y, age, lambda, y1, alpha, d) {
  if (y > y1) {
    return(1)
  }

  not_seroconverted <- exp(-lambda * age)
  prob <- if (y >= 0) not_seroconverted else 0

  y_at_age <- y1 / (1 + d * y1^d * alpha * age)^(1 / d)

  if (y >= y_at_age) {
    seroconverted <- 1 - not_seroconverted
    age_correction <- not_seroconverted / age
    tau <- (y^(-d) - y1^(-d)) / (alpha * d)
    prob <- prob +
      seroconverted * (exp(-lambda * tau) - tau * age_correction)
  }

  prob
}
