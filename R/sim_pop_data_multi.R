#' Simulate multiple data sets
#'
#' @param nclus  number of clusters
#' @param rng_seed starting seed for random number generator,
#' passed to [rngtools::RNGseq()]
#' @param sample_sizes sample sizes to simulate
#' @param lambdas incidence rate, in events/person*year
#' @param num_cores number of cores to use for parallel computations
#' @param verbose whether to report verbose information
#' @param sim_function
#' which function to use: [sim_pop_data()] or [sim_pop_data_2()]
#' @param ... arguments passed to [sim.cs()]
#'
#' @inheritDotParams sim_pop_data
#' @return a [tibble::tibble()]
#' @export
#' @example inst/examples/exm-sim_pop_data_multi.R
sim_pop_data_multi <- function(
  nclus = 10,
  sample_sizes = 100,
  lambdas = c(.05, .1, .15, .2, .3),
  num_cores = max(1, parallel::detectCores() - 1),
  rng_seed = 1234,
  verbose = FALSE,
  sim_function = sim_pop_data,
  ...
) {
  if (verbose) {
    cli::cli_inform("inputs to `sim_pop_data_multi()`:")
    print(environment() |> as.list())
  }

  # `rngtools::setRNG()` in the loop below switches the RNG to
  # L'Ecuyer-CMRG. When `num_cores == 1`, `%dopar%` runs in the calling
  # process, so that switch escapes into the caller's session and silently
  # changes the results of their own `set.seed()` streams afterwards.
  # Restore whatever the caller had on the way out.
  #
  # The kind is captured separately from the seed because it is not
  # recoverable from it when there is no seed to recover: in a session
  # that has not yet drawn a random number, `RNGseed()` returns NULL and
  # `RNGseed(NULL)` only removes `.Random.seed`, leaving the generator
  # kind switched. Reading `RNGkind()` does not itself create a seed, so
  # capturing it costs nothing in the common case.
  old_rng_kind <- RNGkind()
  old_rng_seed <- rngtools::RNGseed()
  on.exit(
    {
      rngtools::RNGseed(old_rng_seed)
      if (is.null(old_rng_seed)) {
        do.call(RNGkind, as.list(old_rng_kind))
        rngtools::RNGseed(NULL)
      }
    },
    add = TRUE
  )

  if (num_cores > 1L) {

    chk <- Sys.getenv("_R_CHECK_LIMIT_CORES_", "")

    if (nzchar(chk) && chk == "TRUE") {
      # use 2 cores in CRAN/Travis/AppVeyor
      num_cores <- 2L
    } else {
      # use all cores in devtools::test()
      num_cores <- num_cores |> check_parallel_cores()
    }



    if (verbose) {
      cli::cli_inform("Setting up parallel processing with
                      `num_cores` = {num_cores}.")
    }
  }

  doParallel::registerDoParallel(cores = num_cores)
  # Tear the workers down on the error path too.
  # As a plain statement after the loop, this was skipped whenever the loop
  # threw, and on Windows the workers outlived the call (#670).
  on.exit(doParallel::stopImplicitCluster(), add = TRUE)
  n_sample_sizes <- length(sample_sizes)
  n_lambda <- length(lambdas)

  # trying to reproduce results using parallel
  n_streams <- n_sample_sizes * n_lambda * nclus
  # `simplify = FALSE` keeps a list of states even for a single stream;
  # otherwise `array()` would keep only the first element of a bare state
  # vector (#554).
  rng <- rngtools::RNGseq(n_streams, rng_seed, simplify = FALSE)

  dimnames1 <-
    list(
      "iteration" = 1:nclus,
      "lambda" = lambdas,
      "sample size" = sample_sizes
    )

  dims1 <-
    vapply(dimnames1, FUN = length, FUN.VALUE = integer(1))

  rng <- rng |>
    array(
      dimnames = dimnames1,
      dim = dims1
    )
  i <- NA
  j <- NA
  r <- NA

  sim_df <-
    foreach::foreach(
      .combine = bind_rows,
      j = seq_along(sample_sizes)

    ) %:%
    foreach::foreach(
      .combine = bind_rows,
      i = seq_along(lambdas)

    ) %:%
    foreach::foreach(
      .combine = bind_rows,
      n = 1:nclus,
      r = rng[1:nclus, i, j]
    ) %dopar% {
      l <- lambdas[i]
      ns <- sample_sizes[j]
      rngtools::setRNG(r)
      sim_function(
        lambda = l,
        n_samples = ns,
        ...
      ) |>
        mutate(
          lambda.sim = l,
          sample_size = ns,
          cluster = n
        ) |>
        structure(r = r)
    }
  sim_df <- sim_df |> set_biomarker_var(biomarker = "antigen_iso")
  return(sim_df)
}

#' @title Simulate multiple data sets
#'
#' @description
#' `r lifecycle::badge("deprecated")`
#'
#' `sim.cs.multi()` was renamed to [sim_pop_data_multi()]
#' to create a more consistent API.
#'
#' @keywords internal
#' @export
sim.cs.multi <- function(...) { # nolint: object_name_linter
  lifecycle::deprecate_soft("1.3.1", "sim.cs.multi()", "sim_pop_data_multi()")
  sim_pop_data_multi(...)
}
