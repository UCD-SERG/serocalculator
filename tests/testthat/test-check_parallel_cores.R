test_that("message is produced when cores are reduced", {
  withr::local_envvar("_R_CHECK_LIMIT_CORES_" = "false")
  check_parallel_cores(Inf) |>
    expect_message(class = "reduced num_cores")
})

test_that("one core is kept free", {
  withr::local_envvar("_R_CHECK_LIMIT_CORES_" = NA)
  local_mocked_bindings(detectCores = function(...) 8L, .package = "parallel")

  expect_identical(check_parallel_cores(3), 3L)
  expect_identical(suppressMessages(check_parallel_cores(100)), 7L)
})

test_that("the result is never less than 1", {
  withr::local_envvar("_R_CHECK_LIMIT_CORES_" = NA)

  # with one core, keeping one free would otherwise leave none
  for (detected in c(1L, NA_integer_)) {
    local_mocked_bindings(
      detectCores = function(...) detected,
      .package = "parallel"
    )
    expect_identical(suppressMessages(check_parallel_cores(2)), 1L)
  }
})

test_that("the core limit set by `R CMD check` is respected", {
  local_mocked_bindings(detectCores = function(...) 100L, .package = "parallel")

  for (limited in c("TRUE", "true", "warn")) {
    withr::local_envvar("_R_CHECK_LIMIT_CORES_" = limited)
    expect_identical(check_parallel_cores(8), 2L)
    expect_identical(check_parallel_cores(1), 1L)
  }

  for (unlimited in c("FALSE", "false", "")) {
    withr::local_envvar("_R_CHECK_LIMIT_CORES_" = unlimited)
    expect_identical(check_parallel_cores(8), 8L)
  }
})
