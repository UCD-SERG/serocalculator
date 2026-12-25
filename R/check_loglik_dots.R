#' Reject arguments that [log_likelihood()] would silently discard
#'
#' @description
#' [log_likelihood()] forwards `...` to [f_dev_joint()],
#' but only on the joint branch;
#' on the composite branch, which is the default,
#' anything in `...` is dropped (#669).
#' An argument that reaches neither used to be dropped without a message,
#' so a mis-parameterized likelihood returned a plausible number
#' instead of an error.
#'
#' @details
#' Only the arguments that [f_dev_joint()] takes and
#' [log_likelihood()] does not supply itself are allowed through.
#' They are accepted on the composite branch as well,
#' where they have no effect,
#' because [est_seroincidence()] routes `id_var` to the likelihood on every
#' fit, composite ones included.
#' Anything else is a caller's mistake, and so is an unnamed argument.
#'
#' @param ... the dots to check
#'
#' @return `NULL`, invisibly
#' @keywords internal
#' @noRd
.check_loglik_dots <- function(...) {
  dots <- rlang::enquos(...)

  if (length(dots) == 0) {
    return(invisible(NULL))
  }

  unnamed <- !nzchar(names(dots))
  if (any(unnamed)) {
    cli::cli_abort(
      c(
        "{.fun log_likelihood} accepts only named arguments in {.arg ...}.",
        "x" = "{cli::qty(sum(unnamed))}{sum(unnamed)} argument{?s}
        {?was/were} passed without a name."
      ),
      class = "unused_loglik_args",
      call = rlang::caller_env()
    )
  }

  known <- setdiff(
    f_dev_joint |> formals() |> names(),
    c("...", log_likelihood |> formals() |> names())
  )
  unknown <- setdiff(names(dots), known)

  if (length(unknown) > 0) {
    cli::cli_abort(
      c(
        "{.fun log_likelihood} does not use {.arg {unknown}}.",
        "x" = "{cli::qty(length(unknown))}{?It/They} would be discarded
        without affecting the result.",
        "i" = "{.arg ...} accepts only {.arg {known}}, which reach
        {.fun f_dev_joint} when {.code method = \"joint\"}."
      ),
      class = "unused_loglik_args",
      call = rlang::caller_env()
    )
  }

  invisible(NULL)
}
