fine_grid <- expand.grid(
  same_sign_r = seq(-.34, 1.0, length.out = 600L),
  opposite_sign_r = seq(-.34, 1.0, length.out = 600L)
)
fine_denom <- with(fine_grid, 1 + same_sign_r - 2 * opposite_sign_r)
fine_lower <- with(fine_grid, 1 + same_sign_r + 2 * opposite_sign_r)
map_raster <- fine_grid[fine_denom > -0.008 & fine_lower > -0.008, , drop = FALSE]
map_raster$variance_ratio <- with(map_raster,
  (1 - (same_sign_r + 2 * opposite_sign_r) / 3) /
    pmax(1 + same_sign_r - 2 * opposite_sign_r, 1e-3)
)
map_raster$log_ratio <- pmax(-1, pmin(1, log10(pmax(map_raster$variance_ratio, 1e-3))))
contour_grid <- fine_grid[fine_denom > 2e-3 & fine_lower > 0 & fine_grid$same_sign_r < 1, , drop = FALSE]
contour_grid$variance_ratio <- with(contour_grid,
  (1 - (same_sign_r + 2 * opposite_sign_r) / 3) /
    (1 + same_sign_r - 2 * opposite_sign_r)
)
boundary_x <- seq(-.34, 1, length.out = 400L)
analytic_boundary <- data.frame(same_sign_r = boundary_x, opposite_sign_r = (1 + boundary_x) / 2)
upper_mask <- data.frame(
  same_sign_r = c(-.35, 1.02, 1.02, -.35),
  opposite_sign_r = c((1 - .35) / 2, (1 + 1.02) / 2, 1.08, 1.08)
)
lower_mask <- data.frame(
  same_sign_r = c(-.35, -.30, -.35),
  opposite_sign_r = c(-(1 - .35) / 2, -.35, -.35)
)
right_mask <- data.frame(
  same_sign_r = c(1, 1.05, 1.05, 1),
  opposite_sign_r = c(-.35, -.35, 1.08, 1.08)
)
bottom_mask <- data.frame(
  same_sign_r = c(-.35, 1.05, 1.05, -.35),
  opposite_sign_r = c(-.35, -.35, -.34, -.34)
)
left_mask <- data.frame(
  same_sign_r = c(-.35, -.34, -.34, -.35),
  opposite_sign_r = c(-.35, -.35, 1.08, 1.08)
)
contour_labels <- data.frame(
  same_sign_r = c(.39, .24, -.24, -.21),
  opposite_sign_r = c(-.26, .16, .065, .245),
  label = c("italic(R) == 0.5", "italic(R) == 1", "italic(R) == 2", "italic(R) == 5"),
  stringsAsFactors = FALSE
)
controlled_populations <- data.frame(
  same_sign_r = c(.50, .30, .70),
  opposite_sign_r = c(.50, .60, .40),
  label = c("1", "2", "3"),
  label_x = c(.555, .348, .645), label_y = c(.50, .575, .415)
)
boundary_plot <- ggplot2::ggplot() +
  ggplot2::geom_raster(data = map_raster, ggplot2::aes(same_sign_r, opposite_sign_r, fill = log_ratio)) +
  ggplot2::geom_contour(data = contour_grid, ggplot2::aes(same_sign_r, opposite_sign_r, z = variance_ratio), breaks = c(.5, 2, 5), linewidth = .25, colour = "grey35") +
  ggplot2::geom_segment(ggplot2::aes(x = -.34, y = -.34, xend = 1, yend = 1), linewidth = .55, colour = "black") +
  ggplot2::geom_polygon(data = upper_mask, ggplot2::aes(same_sign_r, opposite_sign_r), fill = "white", colour = NA) +
  ggplot2::geom_polygon(data = lower_mask, ggplot2::aes(same_sign_r, opposite_sign_r), fill = "white", colour = NA) +
  ggplot2::geom_polygon(data = right_mask, ggplot2::aes(same_sign_r, opposite_sign_r), fill = "white", colour = NA) +
  ggplot2::geom_polygon(data = bottom_mask, ggplot2::aes(same_sign_r, opposite_sign_r), fill = "white", colour = NA) +
  ggplot2::geom_polygon(data = left_mask, ggplot2::aes(same_sign_r, opposite_sign_r), fill = "white", colour = NA) +
  ggplot2::geom_line(data = analytic_boundary, ggplot2::aes(same_sign_r, opposite_sign_r), linewidth = .85, colour = "black") +
  ggplot2::annotate(
    "text", x = .16, y = .63,
    label = "Interaction variance = 0 (inadmissible above)",
    angle = atan(0.5) * 180 / pi, size = 3.1, fontface = "italic", colour = "grey15"
  ) +
  ggplot2::geom_text(data = contour_labels, ggplot2::aes(same_sign_r, opposite_sign_r, label = label), parse = TRUE, colour = "grey20", fontface = "bold", size = 3.05) +
  ggplot2::geom_point(data = controlled_populations,
    ggplot2::aes(same_sign_r, opposite_sign_r),
    shape = 21, size = 3.1, stroke = .85, fill = "white", colour = "black") +
  ggplot2::geom_text(data = controlled_populations,
    ggplot2::aes(label_x, label_y, label = label),
    fontface = "bold", size = 3.5, colour = "black") +
  ggplot2::scale_fill_gradient2(low = "#D55E00", mid = "white", high = "#0072B2", midpoint = 0, breaks = log10(c(.5, 1, 2, 5, 10)), labels = c("0.5", "1", "2", "5", "10"), name = expression(italic(R) == "reconstructed / actual variance"), guide = ggplot2::guide_colourbar(title.position = "top", title.hjust = .5, barwidth = grid::unit(5, "cm"), barheight = grid::unit(.35, "cm"))) +
  ggplot2::scale_x_continuous(
    breaks = c(-.3, 0, .5, 1), labels = c("−.3", "0", ".5", "1")
  ) +
  ggplot2::scale_y_continuous(
    breaks = c(-.3, 0, .5, 1), labels = c("−.3", "0", ".5", "1")
  ) +
  ggplot2::coord_equal(xlim = c(-.34, 1.01), ylim = c(-.34, 1.05), expand = FALSE) +
  ggplot2::annotate("label", x = -.05, y = .15, label = "atop('Overstatement', italic(r)[o] > italic(r)[s])", parse = TRUE, fill = "white", colour = "black", size = 2.95) +
  ggplot2::annotate("label", x = .78, y = -.17, label = "atop('Understatement', italic(r)[o] < italic(r)[s])", parse = TRUE, fill = "white", colour = "black", size = 2.95) +
  ggplot2::labs(x = expression("Mean same-sign correlation (" * italic(r)[s] * ")"), y = expression("Mean opposite-sign correlation (" * italic(r)[o] * ")")) +
  plot_theme(10.5) +
  ggplot2::theme(legend.title = ggplot2::element_text(size = 8.5, colour = "black"))
save_plot(
  boundary_plot, file.path(figure_dir, "correlation-map.png"),
  8.4, 6.7
)
