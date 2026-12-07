geometry_weights <- list(
  "Main effect A" = c(1, 1, -1, -1),
  "Main effect B" = c(1, -1, 1, -1),
  "Interaction A × B" = c(1, -1, -1, 1)
)
geometry_positions <- data.frame(
  condition = c("A1B1", "A1B2", "A2B1", "A2B2"),
  x = c(1, 2, 1, 2), y = c(2, 2, 1, 1)
)
geometry_pairs <- utils::combn(seq_len(4), 2L)
same_label <- "Same-sign pair (positive r increases variance)"
opp_label <- "Opposite-sign pair (positive r reduces variance)"
same_expr <- expression("Same-sign pair (positive " * italic(r) * " increases variance)")
opp_expr <- expression("Opposite-sign pair (positive " * italic(r) * " reduces variance)")
legend_exprs <- stats::setNames(c(same_expr, opp_expr), c(same_label, opp_label))
geometry_cells <- do.call(rbind, lapply(names(geometry_weights), function(effect) {
  weights <- geometry_weights[[effect]]
  data.frame(
    geometry_positions, effect = effect,
    sign = ifelse(weights > 0, "+", "−"),
    sign_fill = ifelse(weights > 0, "Positive weight", "Negative weight")
  )
}))
geometry_edges <- do.call(rbind, lapply(names(geometry_weights), function(effect) {
  weights <- geometry_weights[[effect]]
  data.frame(
    x = geometry_positions$x[geometry_pairs[1L, ]],
    y = geometry_positions$y[geometry_pairs[1L, ]],
    xend = geometry_positions$x[geometry_pairs[2L, ]],
    yend = geometry_positions$y[geometry_pairs[2L, ]],
    effect = effect,
    family = ifelse(
      weights[geometry_pairs[1L, ]] == weights[geometry_pairs[2L, ]],
      same_label, opp_label
    )
  )
}))

geometry_cells$effect <- factor(geometry_cells$effect, levels = names(geometry_weights))
geometry_edges$effect <- factor(geometry_edges$effect, levels = names(geometry_weights))
geometry_plot <- ggplot2::ggplot() +
  ggplot2::geom_segment(
    data = geometry_edges,
    ggplot2::aes(x = x, y = y, xend = xend, yend = yend,
                 colour = family, linetype = family),
    linewidth = 1.15
  ) +
  ggplot2::geom_tile(
    data = geometry_cells, ggplot2::aes(x, y, fill = sign_fill),
    width = .52, height = .52, colour = "grey15", linewidth = .5
  ) +
  ggplot2::geom_text(
    data = geometry_cells, ggplot2::aes(x, y, label = sign),
    size = 6.8, fontface = "bold", colour = "black"
  ) +
  ggplot2::facet_wrap(~ effect, nrow = 1L) +
  ggplot2::scale_colour_manual(
    values = stats::setNames(c("#6A3D9A", "#008080"), c(same_label, opp_label)),
    breaks = c(same_label, opp_label),
    labels = legend_exprs
  ) +
  ggplot2::scale_linetype_manual(
    values = stats::setNames(c("solid", "22"), c(same_label, opp_label)),
    breaks = c(same_label, opp_label),
    labels = legend_exprs
  ) +
  ggplot2::scale_fill_manual(
    values = c("Positive weight" = "#FFFFFF", "Negative weight" = "#F2F3F5"),
    guide = "none"
  ) +
  ggplot2::scale_x_continuous(
    breaks = c(1, 2), labels = c("B1", "B2"),
    limits = c(.35, 2.65), expand = c(0, 0)
  ) +
  ggplot2::scale_y_continuous(
    breaks = c(1, 2), labels = c("A2", "A1"),
    limits = c(.35, 2.65), expand = c(0, 0)
  ) +
  ggplot2::coord_equal(clip = "off") +
  ggplot2::labs(x = "Factor B", y = "Factor A", colour = NULL, linetype = NULL) +
  plot_theme(11.5) +
  ggplot2::theme(
    strip.text = ggplot2::element_text(size = 12, face = "bold"),
    legend.position = "bottom",
    legend.key.width = grid::unit(1.0, "cm"),
    legend.text = ggplot2::element_text(size = 10.5),
    plot.margin = ggplot2::margin(8, 9, 4, 9)
  )
save_plot(geometry_plot, file.path(figure_dir, "contrast-signs.png"), 9.8, 3.85)
