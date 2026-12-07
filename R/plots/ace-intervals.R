ace_plot_data <- ace_intervals
ace_lab_names <- c(
  "Evers" = "Evers", "Gianelli" = "Gianelli", "Glenberg" = "Glenberg",
  "Ibanez" = "Ibáñez", "Thomas.Conwell" = "Thomas & Conwell",
  "bergen" = "Bergen", "bub.masson" = "Bub & Masson",
  "cai" = "Cai", "chaterjee" = "Chatterjee", "cook" = "Cook",
  "juanchich" = "Juanchich", "kaschak" = "Kaschak", "lakens" = "Lakens",
  "lu" = "Lu", "ostarek" = "Ostarek", "thiessen" = "Thiessen",
  "vanPaemel" = "Vanpaemel", "zwaan" = "Zwaan"
)

ace_plot_data$lab_label <- paste0(
  unname(ace_lab_names[ace_plot_data$lab]), " (n = ", ace_plot_data$n, ")"
)
ace_lab_exprs <- stats::setNames(
  parse(text = paste0(
    '"', unname(ace_lab_names[ace_plot_data$lab]), ' (" * italic(n) * " = ', ace_plot_data$n, ')"'
  )),
  ace_plot_data$lab_label
)
ace_plot_data$lab_label <- factor(ace_plot_data$lab_label, levels = rev(ace_plot_data$lab_label))
ace_plot_data$direction <- ifelse(ace_plot_data$ratio < 1, "R < 1", "R > 1")
ace_plot <- ggplot2::ggplot(ace_plot_data, ggplot2::aes(y = lab_label, x = ratio, colour = direction)) +
  ggplot2::geom_vline(xintercept = 1, linewidth = .5, linetype = "dashed") +
  ggplot2::geom_errorbar(ggplot2::aes(xmin = lower, xmax = upper), orientation = "y", width = .18, linewidth = .55) +
  ggplot2::geom_point(size = 2.2) +
  ggplot2::scale_y_discrete(labels = ace_lab_exprs) +
  ggplot2::scale_colour_manual(values = c("R < 1" = "#D55E00", "R > 1" = "#0072B2"),
    breaks = c("R < 1", "R > 1"),
    labels = c(
      "R < 1" = expression("Understatement (" * italic(R) < 1 * ")"),
      "R > 1" = expression("Overstatement (" * italic(R) > 1 * ")")
    )) +
  ggplot2::scale_x_log10(
    limits = c(0.42, 4.1),
    breaks = c(.5, 1, 2, 4),
    labels = c("0.5", "1", "2", "4")
  ) +
  ggplot2::labs(x = expression("Variance ratio, " * italic(R) * " (log scale)"), y = "ACE laboratory", colour = NULL) +
  plot_theme(10) + ggplot2::theme(axis.text.y = ggplot2::element_text(size = 8.5))
save_plot(ace_plot, file.path(figure_dir, "ace-intervals.png"), 8.3, 7.0)
