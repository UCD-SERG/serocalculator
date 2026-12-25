#' Density of an antibody level under the implemented seroresponse model
#'
#' @description
#' An R implementation of the no-noise density that `src/serocalc.c`'s
#' `dnsF()` computes (equation 8 of Teunis et al. 2020),
#' for one antibody level and one set of decay-curve parameters.
#'
#' @details
#' The level `y` is reached a time `tau` after seroconversion,
#' where `tau` solves the decay curve
#' `y = y1 / (1 + d * y1^d * alpha * tau)^(1 / d)`.
#' Levels outside the curve's reachable range,
#' from its value at age `age` up to its peak `y1`, have density 0.
#'
#' The density is a mixture over the time since the most recent
#' seroconversion,
#' with mass `1 - exp(-lambda * age)` on having seroconverted by age `age`.
#' Its second term, `exp(-lambda * age) / age`,
#' is the age-correction term that distinguishes the implemented density from
#' the infinite-horizon one;
#' see `vignettes/methodology/_methods-continued.qmd`,
#' which is commented out of the rendered methodology article.
#'
#' This function exists so that the C code has something independent to be
#' checked against (#693).
#' It is not used by the likelihood.
#'
#' @param y antibody level, a [numeric] scalar
#' @param age age at sampling, in years
#' @param lambda incidence rate, in events per person-year
#' @param y1 peak antibody level, `A` in the C code
#' @param alpha decay rate per year, `k` in the C code;
#'   `curve_params$alpha` is per day, so multiply it by 365.25 first
#' @param d decay shape, one less than `r`
#'
#' @return a [numeric] scalar: the density of `y` at `age`
#' @keywords internal
.dens_time_since_infection <- function(y, age, lambda, y1, alpha, d) {
  y_at_age <- y1 / (1 + d * y1^d * alpha * age)^(1 / d)

  if (y < y_at_age || y > y1) {
    return(0)
  }

  seroconverted <- 1 - exp(-lambda * age)
  age_correction <- exp(-lambda * age) / age
  tau <- (y^(-d) - y1^(-d)) / (alpha * d)

  seroconverted *
    (lambda * exp(-lambda * tau) + age_correction) /
    (alpha * y^(1 + d))
}
