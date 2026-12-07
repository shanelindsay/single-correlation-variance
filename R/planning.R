power_t <- function(n, d) {
  critical <- qt(.975, n - 1)
  pt(-critical, n - 1, ncp = abs(d) * sqrt(n)) +
    1 - pt(critical, n - 1, ncp = abs(d) * sqrt(n))
}

required_n <- function(d) {
  stopifnot(length(d) == 1L, is.finite(d), d > 0)
  lower <- 2L; upper <- 4L
  while (power_t(upper, d) < .8 && upper < 200000L) {
    lower <- upper; upper <- min(200000L, 2L * upper)
  }
  stopifnot(power_t(upper, d) >= .8)
  while (lower + 1L < upper) {
    middle <- as.integer(floor((lower + upper) / 2))
    if (power_t(middle, d) >= .8) upper <- middle else lower <- middle
  }
  upper
}

plan_samples <- function(x, target) {
  rows <- list(); index <- 1L
  for (i in seq_len(nrow(x))) {
    item <- x[i, ]
    variances <- c(full = item$variance_interaction, mean_r = item$mean_r_variance)
    raw_target <- target * item$rms_sd
    true_d <- raw_target / sqrt(item$variance_interaction)
    full_n <- required_n(true_d)
    for (method in names(variances)) {
      n <- required_n(raw_target / sqrt(variances[[method]]))
      rows[[index]] <- data.frame(matrix_id = item$matrix_id, method = method,
        raw_target = raw_target, contrast_d = true_d, n = n,
        n_ratio = n / full_n, power = power_t(n, true_d))
      index <- index + 1L
    }
  }
  do.call(rbind, rows)
}
