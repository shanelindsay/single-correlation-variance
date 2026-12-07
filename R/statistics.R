cells <- c("a1b1", "a1b2", "a2b1", "a2b2")
pairs <- combn(1:4, 2)
weights <- list(main_effect_a = c(-.5, -.5, .5, .5),
                main_effect_b = c(-.5, .5, -.5, .5),
                interaction = c(1, -1, -1, 1))

correlation_matrix <- function(row) {
  r <- diag(4)
  r[t(pairs)] <- as.numeric(row[paste0("r_", apply(pairs, 2, paste0, collapse = ""))])
  r[t(pairs[2:1, ])] <- r[t(pairs)]
  r
}

covariance_matrix <- function(row) {
  sds <- as.numeric(row[paste0("sd_", cells)])
  correlation_matrix(row) * outer(sds, sds)
}

common_covariance <- function(sds, rho) {
  sigma <- rho * outer(sds, sds)
  diag(sigma) <- sds^2
  sigma
}

contrast_variance <- function(sigma, contrast) drop(crossprod(contrast, sigma %*% contrast))

read_matrices <- function(path) {
  x <- read.csv(path, check.names = FALSE, stringsAsFactors = FALSE)
  numeric_columns <- c("n", paste0("mean_", cells), paste0("sd_", cells),
                       paste0("r_", apply(pairs, 2, paste0, collapse = "")))
  stopifnot(nrow(x) > 0L, !anyDuplicated(x$matrix_id),
            all(is.finite(as.matrix(x[numeric_columns]))),
            all(x$n >= 3L & x$n == as.integer(x$n)),
            all(as.matrix(x[paste0("sd_", cells)]) > 0),
            all(x$focal %in% c("yes", "no")))
  for (i in seq_len(nrow(x))) {
    sigma <- covariance_matrix(x[i, ])
    stopifnot(min(eigen(sigma, symmetric = TRUE, only.values = TRUE)$values) >=
                -1e-10 * max(diag(sigma)))
  }
  x
}

matrix_statistics <- function(row) {
  sigma <- covariance_matrix(row)
  corr <- correlation_matrix(row)
  means <- as.numeric(row[paste0("mean_", cells)])
  sds <- sqrt(diag(sigma))
  rho <- mean(corr[upper.tri(corr)])
  approximate <- common_covariance(sds, rho)
  fixed <- common_covariance(sds, .5)
  variances <- vapply(weights, function(w) contrast_variance(sigma, w), numeric(1))
  expected <- contrast_variance(approximate, weights$interaction)
  same <- weights$interaction[pairs[1, ]] == weights$interaction[pairs[2, ]]
  correlations <- corr[t(pairs)]
  stopifnot(all(variances > 0), expected > 0)
  data.frame(mean_interaction = sum(weights$interaction * means),
    rms_sd = sqrt(mean(sds^2)), mean_r = rho,
    same_r = mean(correlations[same]), opposite_r = mean(correlations[!same]),
    variance_a = unname(variances["main_effect_a"]),
    variance_b = unname(variances["main_effect_b"]),
    variance_interaction = unname(variances["interaction"]),
    mean_r_variance = expected, ratio = expected / variances[["interaction"]],
    fixed_ratio = contrast_variance(fixed, weights$interaction) / variances[["interaction"]])
}

analyse_matrices <- function(x) {
  cbind(x, do.call(rbind, lapply(seq_len(nrow(x)), function(i) matrix_statistics(x[i, ]))))
}

compare_effects <- function(x) {
  equal_variances <- cbind(4 * x$variance_a, 4 * x$variance_b, x$variance_interaction)
  full_variances <- cbind(x$variance_a, x$variance_b, x$variance_interaction)
  do.call(rbind, lapply(seq_along(weights), function(j) {
    approximate <- vapply(seq_len(nrow(x)), function(i) {
      contrast_variance(common_covariance(as.numeric(x[i, paste0("sd_", cells)]),
                                         x$mean_r[i]), weights[[j]])
    }, numeric(1))
    data.frame(matrix_id = x$matrix_id, citation_key = x$citation_key, source = x$source,
      effect = names(weights)[j], full_variance = full_variances[, j],
      mean_r_variance = approximate, R = approximate / full_variances[, j],
      equal_scale_variance = equal_variances[, j],
      projected_ratio = rowMeans(equal_variances) / equal_variances[, j])
  }))
}

ratio_summary <- function(ratio, matrices = length(ratio)) {
  stopifnot(length(ratio) > 0, all(is.finite(ratio) & ratio > 0))
  q <- unname(quantile(ratio, c(.25, .5, .75)))
  list(contrasts = length(ratio), matrices = matrices, median = q[2],
    median_display = fmt_num(q[2]), iqr_display = fmt_iqr(ratio),
    range_display = fmt_range(range(ratio)),
    below_one_n = sum(ratio < 1), below_one_pct = fmt_pct(mean(ratio < 1)),
    below_half_n = sum(ratio < .5), below_half_pct = fmt_pct(mean(ratio < .5)),
    above_two_n = sum(ratio > 2), above_two_pct = fmt_pct(mean(ratio > 2)))
}

composition_summary <- function(x) {
  outcome <- function(label) {
    ratio <- x$ratio[x$outcome_type == label]
    list(matrices = length(ratio), median_display = fmt_num(median(ratio)),
      above_two_pct = fmt_pct(mean(ratio > 2)))
  }
  list(accuracy = outcome("Accuracy or error measure"),
    response_time = outcome("Response time or temporal measure"))
}

benchmark <- function(x, draws, seed) {
  set.seed(seed)
  reference <- matrix(NA_real_, draws, nrow(x))
  for (i in seq_len(nrow(x))) {
    sigma <- common_covariance(as.numeric(x[i, paste0("sd_", cells)]), x$mean_r[i])
    samples <- rWishart(draws, x$n[i] - 1L, sigma)
    reference[, i] <- apply(samples, 3, function(sample) {
      sds <- sqrt(diag(sample))
      corr <- sample / outer(sds, sds)
      reconstructed <- common_covariance(sds, mean(corr[upper.tri(corr)]))
      contrast_variance(reconstructed, weights$interaction) /
        contrast_variance(sample, weights$interaction)
    })
  }
  statistics <- function(v) c(median = median(v), proportion_gt_2 = mean(v > 2),
                              proportion_lt_half = mean(v < .5), proportion_lt_1 = mean(v < 1))
  data.frame(statistic = names(statistics(reference)), observed = statistics(x$ratio),
             benchmark = statistics(reference), row.names = NULL)
}

sample_ratios <- function(main) {
  groups <- split(seq_len(nrow(main)), paste(main$citation_key, main$sample, sep = "||"))
  focal_groups <- groups[vapply(groups, function(i) any(main$focal[i] == "yes"), logical(1))]
  list(all = vapply(groups, function(i) median(main$ratio[i]), numeric(1)),
       focal = vapply(focal_groups, function(i) median(main$ratio[i][main$focal[i] == "yes"]), numeric(1)))
}

focal_metadata <- function(main) {
  samples <- sample_ratios(main)
  summarise <- function(r, matrices, publications) list(matrices = matrices,
    samples = length(r), publications = publications, median = median(r),
    median_display = fmt_num(median(r)), iqr_display = fmt_iqr(r),
    below_one_n = sum(r < 1), below_one_pct = fmt_pct(mean(r < 1)),
    above_two_n = sum(r > 2), above_two_pct = fmt_pct(mean(r > 2)))
  focal <- main[main$focal == "yes", ]
  non_ace_focal <- focal[focal$source != "ACE", ]
  non_ace_samples <- sample_ratios(main[main$source != "ACE", ])
  list(focal_sample_summary = summarise(
      samples$focal, nrow(focal), length(unique(focal$citation_key))
    ),
    non_ace_focal_sample_summary = summarise(
      non_ace_samples$focal, nrow(non_ace_focal),
      length(unique(non_ace_focal$citation_key))
    ),
    all_sample_summary = summarise(samples$all, nrow(main), length(unique(main$citation_key))))
}
