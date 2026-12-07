reconstruction_table <- function(x) {
  row <- function(z, method, column) {
    r <- z[[column]]; middle <- r >= .5 & r <= 2
    data.frame(Approximation = method, Matrices = nrow(z),
      `Median R` = fmt_num(median(r)), `IQR R` = fmt_iqr(r),
      `R < 0.5, n (%)` = paste0(sum(r < .5), " (", fmt_pct(mean(r < .5)), ")"),
      `0.5–2, n (%)` = paste0(sum(middle), " (", fmt_pct(mean(middle)), ")"),
      `R > 2, n (%)` = paste0(sum(r > 2), " (", fmt_pct(mean(r > 2)), ")"), check.names = FALSE)
  }
  rbind(row(x, "Mean observed correlation", "ratio"),
    row(x, "Fixed correlation (.50)", "fixed_ratio"))
}

source_table <- function(x) {
  families <- c("OpenCogData", "ACE", "SRO", "Bissett", "DMCC", "Zwaan", "Hedge")
  display_names <- c(
    "OpenCogData" = "OpenCogData",
    "ACE" = "ACE (Morey et al., 2022)",
    "SRO" = "Self-Regulation Ontology (Eisenberg et al., 2019)",
    "Bissett" = "Bissett et al. (2024)",
    "DMCC" = "DMCC (Etzel et al., 2022)",
    "Zwaan" = "Zwaan et al. (2018)",
    "Hedge" = "Hedge et al. (2018)"
  )
  outcomes <- c("Response time or temporal measure" = "Response time",
    "Accuracy or error measure" = "Accuracy or error",
    "Choice, response, or probability measure" = "Choice or probability",
    "Neural, physiological, or oculomotor" = "Physiological or oculomotor",
    "Model-derived or composite measure" = "Model-derived",
    "Score, reward, or rating" = "Ratings or scores")
  stopifnot(all(x$outcome_type %in% names(outcomes)))
  do.call(rbind, lapply(families, function(source) {
    z <- x[x$source == source, ]
    used <- unique(unname(outcomes[z$outcome_type])); used <- used[order(match(used, unname(outcomes)))]
    data.frame(Source = unname(display_names[source]), Publications = length(unique(z$citation_key)),
      Matrices = nrow(z), `Outcome types` = paste(used, collapse = ", "),
      `Complete-case n` = if (min(z$n) == max(z$n)) as.character(min(z$n)) else
        paste0(min(z$n), "–", max(z$n)), `Median R` = fmt_num(median(z$ratio)), check.names = FALSE)
  }))
}

effect_table <- function(effects) {
  groups <- c("main_effect_a", "main_effect_b", "main_effects", "interaction")
  labels <- c("Main effect A", "Main effect B", "Both main effects", "Interaction")
  do.call(rbind, lapply(seq_along(groups), function(i) {
    r <- effects$R[if (groups[i] == "main_effects") effects$effect != "interaction" else effects$effect == groups[i]]
    x <- ratio_summary(r)
    data.frame(Effect = labels[i], Contrasts = length(r), `Median R` = x$median_display,
      `R < 1, n (%)` = paste0(x$below_one_n, " (", x$below_one_pct, ")"),
      `R < 0.5, n (%)` = paste0(x$below_half_n, " (", x$below_half_pct, ")"),
      `R > 2, n (%)` = paste0(x$above_two_n, " (", x$above_two_pct, ")"), check.names = FALSE)
  }))
}

corpus_overview_table <- function(x) {
  samples <- sample_ratios(x)
  ratios <- list(x$ratio, vapply(split(x$ratio, x$citation_key), median, numeric(1)),
                 samples$all, samples$focal)
  labels <- c("All matrices", "Publication medians", "All participant-sample medians",
              "Focal participant-sample medians")
  do.call(rbind, lapply(seq_along(ratios), function(i) {
    r <- ratios[[i]]
    data.frame(Unit = labels[i], Count = length(r),
      `Median (IQR)` = paste0(fmt_num(median(r)), " (", fmt_iqr(r), ")"),
      `% below 1` = fmt_pct(mean(r < 1)), `% above 2` = fmt_pct(mean(r > 2)), check.names = FALSE)
  }))
}
