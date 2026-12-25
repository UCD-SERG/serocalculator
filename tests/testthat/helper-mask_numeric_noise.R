# Masks for the numbers `stats::nlm()` prints in verbose output, whose last
# digits depend on floating-point details of the platform and the package
# versions, so that a snapshot of them fails across CI runs (#703, #713).
# The near-zero final gradient is replaced outright, since rounding leaves
# its exponent in place; every other printed number is rounded to five
# significant digits, which keeps the snapshot meaningful without recording
# digits that no two platforms agree on.
mask_near_zero_gradient <- function(lines) {
  gsub(
    pattern = "^(\\s*\\[1\\] )-?[0-9.]+e-(0[5-9]|[1-9][0-9])$",
    replacement = "\\1<near zero>",
    x = lines
  )
}

round_printed_numbers <- function(lines, digits = 5, near_zero = 1e-2) {
  pattern <- "^(\\s*\\[1\\] )(-?[0-9][0-9.]*(e[-+]?[0-9]+)?)$"
  hit <- grepl(pattern, lines)
  numbers <- sub(pattern, "\\2", lines[hit]) |> as.numeric()
  shown <- numbers |>
    signif(digits = digits) |>
    vapply(
      FUN = format,
      FUN.VALUE = character(1),
      scientific = FALSE,
      trim = TRUE
    )
  # A gradient this close to zero is the converged one, whose leading digits
  # are themselves platform noise: Ubuntu printed -0.0035022 where this
  # container printed -0.0035020, so rounding alone does not settle it.
  shown[numbers != 0 & abs(numbers) < near_zero] <- "<near zero>"
  lines[hit] <- paste0(sub(pattern, "\\1", lines[hit]), shown)
  lines
}

mask_numeric_noise <- function(lines) {
  lines |>
    mask_near_zero_gradient() |>
    round_printed_numbers()
}
