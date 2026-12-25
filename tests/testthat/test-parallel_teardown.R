test_that("sim_pop_data_multi() stops its workers when the loop fails (#670)", {
  torn_down <- FALSE
  # the real teardown still runs: on Windows the workers are separate
  # processes, and one that is never stopped leaves a temp directory behind
  # that `R CMD check --as-cran` reports as detritus
  real_teardown <- doParallel::stopImplicitCluster
  local_mocked_bindings(
    stopImplicitCluster = function(...) {
      torn_down <<- TRUE
      real_teardown()
    },
    .package = "doParallel"
  )

  failing_sim <- function(...) {
    cli::cli_abort("simulated failure", class = "simulated_failure")
  }

  expect_error(
    sim_pop_data_multi(
      curve_params = typhoid_curves_nostrat_100,
      lambdas = 0.1,
      sample_sizes = 10,
      antigen_isos = "HlyE_IgG",
      num_cores = 1L,
      sim_function = failing_sim
    ),
    # `foreach` wraps a worker's error, so its class does not survive
    regexp = "simulated failure"
  )
  expect_true(torn_down)
})

test_that("est_seroincidence_by() stops its cluster when a step fails (#670)", {
  torn_down <- FALSE
  # `makeCluster()` is mocked as well, so no worker process is started and
  # the recorded teardown has nothing real left to stop; a test that started
  # workers and then swallowed their teardown is what left detritus behind
  # on Windows.
  local_mocked_bindings(
    makeCluster = function(...) structure(list(), class = "mock_cluster"),
    stopCluster = function(cl, ...) {
      torn_down <<- TRUE
      invisible(NULL)
    },
    # the first use of the cluster after the teardown is registered
    clusterExport = function(...) {
      cli::cli_abort("simulated failure", class = "simulated_failure")
    },
    .package = "parallel"
  )

  expect_error(
    est_seroincidence_by(
      strata = "catchment",
      pop_data = sees_pop_data_pk_100,
      sr_params = typhoid_curves_nostrat_100,
      noise_params = example_noise_params_pk,
      antigen_isos = "HlyE_IgG",
      curve_strata_varnames = NULL,
      noise_strata_varnames = NULL,
      num_cores = 2L
    ),
    class = "simulated_failure"
  )
  expect_true(torn_down)
})
