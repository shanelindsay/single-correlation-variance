main_a <- effects[
  effects$effect == "main_effect_a", , drop = FALSE
]
main_b <- effects[
  effects$effect == "main_effect_b", , drop = FALSE
]
interaction <- effects[
  effects$effect == "interaction", , drop = FALSE
]

q <- interaction$equal_scale_variance /
  ((main_a$equal_scale_variance + main_b$equal_scale_variance) / 2)
identity_data <- data.frame(
  q = q,
  R = interaction$R,
  source = interaction$source,
  stringsAsFactors = FALSE
)
identity_data$direction <- ifelse(identity_data$R < 1, "R < 1", "R > 1")
identity_data$kind <- ifelse(
  identity_data$source == "ACE", "ACE laboratories (18)", "Other datasets (326)"
)

direction_palette <- c("R < 1" = "#D55E00", "R > 1" = "#0072B2")
curve_data <- data.frame(
  q = exp(seq(log(min(identity_data$q) * .85),
              log(max(identity_data$q) * 1.2), length.out = 500L))
)
curve_data$R <- (1 + 2 / curve_data$q) / 3
identity_plot <- ggplot2::ggplot(identity_data, ggplot2::aes(x = q, y = R)) +
  ggplot2::geom_vline(xintercept = 1, linetype = "dashed",
                       linewidth = .6, colour = "grey45") +
  ggplot2::geom_hline(yintercept = 1, linetype = "dashed",
                       linewidth = .6, colour = "grey45") +
  ggplot2::geom_line(
    data = curve_data, ggplot2::aes(x = q, y = R),
    inherit.aes = FALSE, colour = "black", linewidth = .9
  ) +
  ggplot2::annotate(
    "text", x = .20, y = 10.5,
    label = "italic(R) == (1 + 2 / italic(q)) / 3",
    parse = TRUE, size = 3.4, colour = "grey15", hjust = 0
  ) +
  ggplot2::geom_point(
    data = identity_data[identity_data$kind == "Other datasets (326)", ],
    ggplot2::aes(colour = direction, shape = kind),
    size = 1.55, alpha = .55
  ) +
  ggplot2::geom_point(
    data = identity_data[identity_data$kind == "ACE laboratories (18)", ],
    ggplot2::aes(x = q, y = R),
    shape = 17, size = 3.4, colour = "grey15", show.legend = FALSE
  ) +
  ggplot2::geom_point(
    data = identity_data[identity_data$kind == "ACE laboratories (18)", ],
    ggplot2::aes(colour = direction, shape = kind),
    size = 2.65, alpha = 1
  ) +
  ggplot2::scale_colour_manual(
    values = direction_palette,
    breaks = c("R < 1", "R > 1"),
    labels = c(
      expression("Understatement (" * italic(R) < 1 * ")"),
      expression("Overstatement (" * italic(R) > 1 * ")")
    ),
    guide = ggplot2::guide_legend(order = 1, override.aes = list(size = 2.6, alpha = 1))
  ) +
  ggplot2::scale_shape_manual(
    values = c("Other datasets (326)" = 16, "ACE laboratories (18)" = 17),
    breaks = c("Other datasets (326)", "ACE laboratories (18)"),
    guide = ggplot2::guide_legend(
      order = 2,
      override.aes = list(
        shape = c(21, 24), fill = "white", colour = "grey15",
        size = c(2.3, 2.8), stroke = 0.75, alpha = 1
      )
    )
  ) +
  ggplot2::scale_x_log10(
    breaks = c(.02, .05, .1, .2, .5, 1, 2, 5),
    labels = c("0.02", "0.05", "0.1", "0.2", "0.5", "1", "2", "5")
  ) +
  ggplot2::scale_y_log10(
    breaks = c(.5, 1, 2, 5, 10, 20, 40),
    labels = c("0.5", "1", "2", "5", "10", "20", "40")
  ) +
  ggplot2::labs(
    x = expression(italic(q) == "interaction variance / mean main effect variance"),
    y = expression("Exact interaction variance ratio, " * italic(R)),
    colour = NULL, shape = NULL
  ) +
  plot_theme(10) +
  ggplot2::theme(
    legend.position = "bottom",
    legend.text = ggplot2::element_text(size = 8.4),
    axis.text = ggplot2::element_text(size = 8.6)
  )
save_plot(identity_plot, file.path(figure_dir, "equal-sd-projection.png"), 8.4, 6.3)

effect_plot_data <- effects
effect_plot_data$Effect <- factor(
  ifelse(effect_plot_data$effect == "interaction",
         paste0("Interaction (", nrow(main), ")"),
         paste0("Main effects (", 2L * nrow(main), ")")),
  levels = c(
    paste0("Main effects (", 2L * nrow(main), ")"),
    paste0("Interaction (", nrow(main), ")")
  )
)
effect_plot_data$direction <- ifelse(effect_plot_data$R < 1, "R < 1", "R > 1")
effect_plot <- ggplot2::ggplot() +
  ggplot2::geom_vline(
    xintercept = c(.5, 1, 2), linetype = c("dashed", "solid", "dashed"),
    linewidth = .5, colour = "grey50"
  ) +
  ggplot2::geom_boxplot(
    data = effect_plot_data, ggplot2::aes(x = R, y = Effect),
    orientation = "y", width = .4, outlier.shape = NA,
    fill = "white", colour = "grey25", linewidth = .55
  ) +
  ggplot2::geom_point(
    data = effect_plot_data, ggplot2::aes(x = R, y = Effect, colour = direction),
    position = ggplot2::position_jitter(width = 0, height = .18, seed = 20261024),
    size = .85, alpha = .27
  ) +
  ggplot2::scale_x_log10(
    breaks = c(.25, .5, 1, 2, 5, 10, 25, 50),
    labels = c("0.25", "0.5", "1", "2", "5", "10", "25", "50")
  ) +
  ggplot2::scale_colour_manual(
    values = direction_palette, breaks = c("R < 1", "R > 1"),
    labels = c(
      expression("Understatement (" * italic(R) < 1 * ")"),
      expression("Overstatement (" * italic(R) > 1 * ")")
    ),
    guide = ggplot2::guide_legend(override.aes = list(size = 2.7, alpha = 1))
  ) +
  ggplot2::labs(
    tag = "B",
    x = expression("Variance ratio, " * italic(R) * " (log scale)"), y = NULL,
    colour = NULL
  ) +
  plot_theme(11) +
  ggplot2::theme(
    plot.tag = ggplot2::element_text(face = "bold", size = 13),
    axis.text.y = ggplot2::element_text(size = 10.5),
    legend.position = "bottom",
    legend.text = ggplot2::element_text(size = 9.8),
    plot.margin = ggplot2::margin(8, 12, 6, 8)
  )

save_two_panel(
  projection_plot, effect_plot,
  file.path(figure_dir, "effect-variance-ratios.png"),
  width = 10.8, height = 4.55
)
