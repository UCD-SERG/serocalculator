#' Limit a requested number of cores to what the environment allows
#'
#' Applies two limits, in order:
#'
#' 1. `R CMD check` may set the `_R_CHECK_LIMIT_CORES_` environment variable,
#'    as CRAN does. Any non-empty value other than `"false"` limits the result
#'    to 2 cores, following the rule that [parallel::makeCluster()] enforces.
#' 2. One of the computer's cores is kept free, unless it has only one
#'    or the number of cores is unknown; the result is then 1.
#'
#' @param num_cores the requested number of cores
#'
#' @returns an [integer()] of length 1, never less than 1
#' @keywords internal
check_parallel_cores <- function(num_cores) {
  check_limit <- "_R_CHECK_LIMIT_CORES_" |> Sys.getenv() |> tolower()
  if (nzchar(check_limit) && check_limit != "false") {
    num_cores <- min(num_cores, 2L)
  }

  # `detectCores()` returns `NA` where it cannot tell how many cores there are
  detected_cores <- parallel::detectCores()
  max_cores <- max(1L, detected_cores - 1L, na.rm = TRUE)

  if (num_cores > max_cores) {
    num_cores <- max_cores

    cli::cli_inform(
      class = "reduced num_cores",
      c(
        "Reduced `num_cores` to {num_cores}
        to avoid destabilizing the computer.",
        "i" = if (is.na(detected_cores)) {
          "The number of available cores could not be determined."
        } else {
          "Number of cores detected: {detected_cores}."
        }
      )
    )
  }

  as.integer(num_cores)
}
