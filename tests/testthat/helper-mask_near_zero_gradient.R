# Mask the near-zero final gradient that `stats::nlm()` prints in verbose
# output. Its exact value depends on floating-point details of the platform
# and package versions, so a snapshot of it fails across CI runs (#703).
mask_near_zero_gradient <- function(lines) {
  gsub(
    pattern = "^(\\s*\\[1\\] )-?[0-9.]+e-(0[5-9]|[1-9][0-9])$",
    replacement = "\\1<near zero>",
    x = lines
  )
}
