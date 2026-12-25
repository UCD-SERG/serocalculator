#' Warn about arguments that the simulation function does not recognize
#'
#' [sim_pop_data()] and [sim_pop_data_2()] both accept `...`,
#' so a misspelled argument name reaches them without an error.
#' It then usually has no effect,
#' but an abbreviation of `lambda` changes the simulated rate.
#' This helper reports such names before the simulation starts.
#'
#' A user-supplied `sim_function` may use its own `...`,
#' so its arguments are not checked.
#'
#' @param arg_names a [character()] vector of argument names,
#' or `NULL` if there are none
#' @param sim_function the function that will receive the arguments
#'
#' @returns `arg_names`, invisibly
#' @keywords internal
.warn_unused_sim_args <- function(arg_names, sim_function) {
  is_checkable <-
    identical(sim_function, sim_pop_data) ||
    identical(sim_function, sim_pop_data_2)

  if (!is_checkable) {
    return(invisible(arg_names))
  }

  # `sim_pop_data_multi()` sets `lambda` and `n_samples` itself,
  # so an abbreviation of either cannot refer to those arguments
  known_args <- sim_function |>
    formals() |>
    names() |>
    setdiff(c("...", "lambda", "n_samples"))
  # `pmatch()` because R accepts unambiguous abbreviations of argument names
  is_unused <- nzchar(arg_names) & is.na(pmatch(arg_names, known_args))
  unused_args <- arg_names[is_unused]

  if (length(unused_args) > 0) {
    cli::cli_warn(
      class = "unused_sim_args",
      c(
        "Unrecognized argument{?s}: {.arg {unused_args}}.",
        "i" = "See {.help serocalculator::sim_pop_data_multi}
        for the available arguments."
      )
    )
  }

  invisible(arg_names)
}
