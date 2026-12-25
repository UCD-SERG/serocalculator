test_that("sim_pop_data_multi() stops its workers when the loop fails (#670)", {
  torn_down <- FALSE
  local_mocked_bindings(
    stopImplicitCluster = function(...) {
      torn_down <<- TRUE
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

test_that("est_seroincidence_by()'s teardown survives a later on.exit()", {
  # `add = TRUE` is what stops a handler registered later in the same frame
  # from replacing the cluster teardown (#670)
  teardown_line <- est_seroincidence_by |>
    body() |>
    deparse() |>
    grep(pattern = "stopCluster", value = TRUE)

  expect_length(teardown_line, 1)
  expect_match(teardown_line, "add = TRUE")
})
