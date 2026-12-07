watson_summary <- function(item, plans) {
  stopifnot(nrow(item) == 1L)
  plan <- plans[plans$matrix_id == item$matrix_id, ]
  plan <- plan[match(c("full", "mean_r"), plan$method), ]
  sigma <- covariance_matrix(item)
  corr <- correlation_matrix(item)
  sds <- sqrt(diag(sigma))
  reward <- c(1, -1, 1, -1)
  observed <- contrast_variance(sigma, reward)
  approximate <- contrast_variance(common_covariance(sds, item$mean_r), reward)
  same <- reward[pairs[1, ]] == reward[pairs[2, ]]
  r <- corr[t(pairs)]
  stopifnot(observed > 0, approximate > 0)
  reward_summary <- list(variance_ratio = approximate / observed,
    variance_ratio_display = fmt_num(approximate / observed),
    full_sd_pp_display = fmt_num(100 * sqrt(observed), 1),
    mean_r_sd_pp_display = fmt_num(100 * sqrt(approximate), 1),
    same_sign_r_display = fmt_r(mean(r[same])),
    opposite_sign_r_display = fmt_r(mean(r[!same])))
  list(n = as.integer(item$n), R = fmt_num(item$ratio),
    mean_r = fmt_r(item$mean_r),
    same_sign_r = fmt_r(item$same_r), opposite_sign_r = fmt_r(item$opposite_r),
    full_sd_pp_display = fmt_num(100 * sqrt(item$variance_interaction), 1),
    mean_r_sd_pp_display = fmt_num(100 * sqrt(item$mean_r_variance), 1),
    full_se_pp_display = fmt_num(100 * sqrt(item$variance_interaction / item$n), 1),
    target_pp_display = fmt_num(100 * plan$raw_target[1], 1),
    planning_dz_display = fmt_num(plan$contrast_d[1], 2),
    planning_n = list(full = as.integer(plan$n[1]), mean_r = as.integer(plan$n[2])),
    reward_main_effect = reward_summary)
}

watson_table <- function(watson) {
  rows <- lapply(c("exp2", "exp1"), function(experiment) {
    x <- watson[[experiment]]; r <- x$reward_main_effect
    data.frame(`Experiment (observed n)` = rep(paste0(sub("exp", "", experiment), " (", x$n, ")"), 2),
      Effect = c("Interaction", "Reward main effect"),
      `Same-sign r` = c(x$same_sign_r, r$same_sign_r_display),
      `Opposite-sign r` = c(x$opposite_sign_r, r$opposite_sign_r_display),
      `Observed SD (pp)` = c(x$full_sd_pp_display, r$full_sd_pp_display),
      `Mean-correlation SD (pp)` = c(x$mean_r_sd_pp_display, r$mean_r_sd_pp_display),
      R = c(x$R, r$variance_ratio_display),
      check.names = FALSE)
  })
  do.call(rbind, rows)
}

effect_summary <- function(effects, main) {
  a <- effects[effects$effect == "main_effect_a", ]
  b <- effects[effects$effect == "main_effect_b", ]
  ab <- effects[effects$effect == "interaction", ]
  r <- cbind(a$R, b$R, ab$R)
  ace <- ab$source == "ACE"
  agreement <- sign(ab$R - 1) == sign(ab$projected_ratio - 1)
  list(matrices = nrow(ab), main_effects = ratio_summary(c(a$R, b$R), matrices = nrow(ab)),
    opposite_directions_n = sum(apply(r, 1, min) < 1 & apply(r, 1, max) > 1),
    interaction_over_main_under_n = sum(ab$R > 1 & (a$R < 1 | b$R < 1)),
    interaction_below_main_average_n = sum(ab$projected_ratio > 1),
    focal_interaction_below_main_average_n = sum(ab$projected_ratio[main$focal == "yes"] > 1),
    focal_matrices = sum(main$focal == "yes"),
    ace_interaction_above_main_average_n = sum(ab$projected_ratio[ace] < 1),
    equal_sd_projection = list(agreement_n = sum(agreement), matrices = nrow(ab),
      ace_agreement_n = sum(agreement[ace]), ace_matrices = sum(ace)))
}

make_summary <- function(main, effects, plans, ace_intervals, benchmark) {
  ace <- main[main$source == "ACE", ]
  low <- ace[which.min(ace$ratio), ]; high <- ace[which.max(ace$ratio), ]
  plan <- plans[plans$matrix_id == low$matrix_id, ]
  plan <- plan[match(c("full", "mean_r"), plan$method), ]
  watson <- list(
    exp1 = watson_summary(main[main$citation_key == "watson2019" & main$sample == "exp1", ], plans),
    exp2 = watson_summary(main[main$citation_key == "watson2019" & main$sample == "exp2", ], plans))
  balanced <- vapply(split(main$ratio, main$citation_key), median, numeric(1))
  mean_r_plans <- plans[plans$method == "mean_r", ]
  underpowered <- mean_r_plans[mean_r_plans$n_ratio < 1, ]
  minimum <- main[which.min(main$ratio), ]; maximum <- main[which.max(main$ratio), ]
  ab <- effects[effects$effect == "interaction", ]
  presentation <- list(main_matrix_n = nrow(main),
    q_below_one_n = sum(ab$projected_ratio > 1),
    ace_q_above_one_n = sum(ab$projected_ratio[ab$source == "ACE"] < 1),
    ace_laboratories_n = sum(ab$source == "ACE"),
    equal_sd_sign_disagreement_n = sum(sign(ab$R - 1) != sign(ab$projected_ratio - 1)),
    main_effect_contrasts_n = nrow(effects) - nrow(ab),
    source_family_table_matrices_n = nrow(main),
    source_family_table_publications_n = length(unique(main$citation_key)))
  list(
    corpus = list(presentation = presentation, primary_matrices = nrow(main), primary_records = length(unique(main$citation_key)),
      primary_n_min = min(main$n), primary_n_max = max(main$n), primary_n_below_20 = sum(main$n < 20),
      composition = composition_summary(main), focal_subset = focal_metadata(main),
      extremes = list(min_ratio_display = fmt_num(minimum$ratio),
        max_ratio_display = fmt_num(maximum$ratio), min_matrix_id = minimum$matrix_id,
        max_matrix_id = maximum$matrix_id)),
    ratio_distribution = list(primary = ratio_summary(main$ratio),
      fixed_50_primary = ratio_summary(main$fixed_ratio),
      primary_publication_balanced = list(median_display = fmt_num(median(balanced))),
      d_ratio_empirical_median = list(primary_display = fmt_num(median(1 / sqrt(main$ratio))))),
    effect_comparisons = effect_summary(effects, main), watson = watson,
    ace = list(laboratories = nrow(ace_intervals), complete_participants = sum(ace_intervals$n),
      below_one_n = sum(ace_intervals$ratio < 1), above_one_n = sum(ace_intervals$ratio > 1),
      intervals_entirely_below_one = sum(ace_intervals$upper < 1),
      intervals_entirely_above_one = sum(ace_intervals$lower > 1),
      intervals_including_one = sum(ace_intervals$lower <= 1 & ace_intervals$upper >= 1),
      point_min_display = fmt_num(min(ace_intervals$ratio)),
      point_median_display = fmt_num(median(ace_intervals$ratio)),
      low_example = list(mean_r = fmt_r(low$mean_r), same_r = fmt_r(low$same_r),
        opposite_r = fmt_r(low$opposite_r), planning_target_ms_display = fmt_num(plan$raw_target[1], 0),
        full_contrast_sd_display = fmt_num(sqrt(low$variance_interaction), 0),
        mean_r_contrast_sd_display = fmt_num(sqrt(low$mean_r_variance), 0),
        full_n = as.integer(plan$n[1]), mean_r_n = as.integer(plan$n[2]),
        mean_r_power_display = fmt_pct(plan$power[2])),
      high_example = list(mean_r = fmt_r(high$mean_r), same_r = fmt_r(high$same_r),
        opposite_r = fmt_r(high$opposite_r), R = fmt_num(high$ratio))),
    planning = list(primary_d40 = list(mean_r_common_correlation = list(
      cases = nrow(mean_r_plans),
      below_one_n = nrow(underpowered),
      above_one_n = sum(mean_r_plans$n_ratio > 1),
      median_n_ratio_display = fmt_num(median(mean_r_plans$n_ratio)),
      underpowered = list(
        median_power = median(underpowered$power),
        quartiles = unname(quantile(underpowered$power, c(.25, .75))),
        minimum_power = min(underpowered$power),
        below_70_pct_n = sum(underpowered$power < .70),
        ace_median_power = median(underpowered$power[underpowered$matrix_id %in% ace$matrix_id])
      )))),
    sampling_noise = list(scenarios = list(mean_r = list(
      benchmark_median_display = fmt_num(benchmark$benchmark[benchmark$statistic == "median"]),
      benchmark_above_two_pct = fmt_pct(benchmark$benchmark[benchmark$statistic == "proportion_gt_2"]),
      benchmark_below_one_pct = fmt_pct(benchmark$benchmark[benchmark$statistic == "proportion_lt_1"])))))
}
