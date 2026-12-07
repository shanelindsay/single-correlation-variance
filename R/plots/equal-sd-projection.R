projection_trace <- rowSums(as.matrix(main[c(
  "sd_a1b1", "sd_a1b2", "sd_a2b1", "sd_a2b2"
)]) ^ 2)
projection_a <- main$variance_a
projection_b <- main$variance_b
projection_ab <- main$variance_interaction / 4
projection_intercept <- projection_trace - projection_a - projection_b - projection_ab
projected_points <- data.frame(
  same_sign_r = (projection_intercept - projection_a - projection_b + projection_ab) / projection_trace,
  opposite_sign_r = (projection_intercept - projection_ab) / projection_trace,
  projected_R = (projection_a + projection_b + projection_ab) / (3 * projection_ab),
  source = main$source
)
projected_points$direction <- ifelse(
  projected_points$projected_R < 1, "R < 1", "R > 1"
)
projected_points$point_type <- ifelse(
  projected_points$source == "ACE", "ACE laboratories (18)", "Other datasets (326)"
)

right_x_min <- min(-.86, min(projected_points$same_sign_r) - .025)
right_grid <- expand.grid(
  same_sign_r = seq(right_x_min, 1.0, length.out = 520L),
  opposite_sign_r = seq(-.35, 1.0, length.out = 460L)
)
proj_denom <- with(right_grid, 1 + same_sign_r - 2 * opposite_sign_r)
proj_lower <- with(right_grid, 1 + same_sign_r + 2 * opposite_sign_r)
proj_raster <- right_grid[proj_denom > -0.01 & proj_lower > -0.01, , drop = FALSE]
proj_raster$R <- with(proj_raster,
  (1 - (same_sign_r + 2 * opposite_sign_r) / 3) /
    pmax(1 + same_sign_r - 2 * opposite_sign_r, 1e-3)
)
proj_raster$log_R <- pmax(-1, pmin(1, log10(pmax(proj_raster$R, 1e-3))))
proj_contours <- right_grid[proj_denom > 2e-3 & proj_lower > 0 & right_grid$same_sign_r < 1, , drop = FALSE]
proj_contours$R <- with(proj_contours,
  (1 - (same_sign_r + 2 * opposite_sign_r) / 3) /
    (1 + same_sign_r - 2 * opposite_sign_r)
)
projection_palette <- c("R < 1" = "#D55E00", "R > 1" = "#0072B2")
proj_upper_line <- data.frame(same_sign_r = seq(right_x_min, 1, length.out = 300L))
proj_upper_line$opposite_sign_r <- (1 + proj_upper_line$same_sign_r) / 2
proj_upper_mask <- data.frame(
  same_sign_r = c(right_x_min - .02, 1.02, 1.02, right_x_min - .02),
  opposite_sign_r = c((1 + right_x_min - .02) / 2, (1 + 1.02) / 2, 1.05, 1.05)
)
proj_lower_mask <- data.frame(
  same_sign_r = c(right_x_min - .02, -.30, right_x_min - .02),
  opposite_sign_r = c(-(1 + right_x_min - .02) / 2, -.35, -.36)
)
proj_right_mask <- data.frame(
  same_sign_r = c(1, 1.03, 1.03, 1),
  opposite_sign_r = c(-.36, -.36, 1.05, 1.05)
)
proj_diag_x0 <- max(right_x_min, -.35)
proj_contour_labels <- data.frame(
  same_sign_r = c(-.60, -.43, -.10, .58),
  opposite_sign_r = c(.01, -.12, -.25, -.24),
  label = c("italic(R) == 5", "italic(R) == 2", "italic(R) == 1", "italic(R) == 0.5"),
  stringsAsFactors = FALSE
)

projection_plot <- ggplot2::ggplot() +
  ggplot2::geom_raster(
    data = proj_raster,
    ggplot2::aes(x = same_sign_r, y = opposite_sign_r, fill = log_R),
    alpha = .20
  ) +
  ggplot2::geom_contour(
    data = proj_contours,
    ggplot2::aes(x = same_sign_r, y = opposite_sign_r, z = R),
    breaks = c(.5, 2, 5), colour = "grey65", linewidth = .3
  ) +
  ggplot2::geom_segment(
    ggplot2::aes(x = proj_diag_x0, y = proj_diag_x0, xend = 1, yend = 1),
    colour = "grey40", linewidth = .5
  ) +
  ggplot2::geom_polygon(data = proj_upper_mask, ggplot2::aes(x = same_sign_r, y = opposite_sign_r), fill = "white", colour = NA) +
  ggplot2::geom_polygon(data = proj_lower_mask, ggplot2::aes(x = same_sign_r, y = opposite_sign_r), fill = "white", colour = NA) +
  ggplot2::geom_polygon(data = proj_right_mask, ggplot2::aes(x = same_sign_r, y = opposite_sign_r), fill = "white", colour = NA) +
  ggplot2::geom_line(data = proj_upper_line, ggplot2::aes(x = same_sign_r, y = opposite_sign_r), colour = "grey25", linewidth = .6) +
  ggplot2::geom_text(
    data = proj_contour_labels,
    ggplot2::aes(x = same_sign_r, y = opposite_sign_r, label = label),
    parse = TRUE, colour = "grey30", size = 2.85
  ) +
  ggplot2::geom_point(
    data = projected_points[projected_points$point_type == "Other datasets (326)", ],
    ggplot2::aes(x = same_sign_r, y = opposite_sign_r,
                 colour = direction, shape = point_type),
    size = 1.5, alpha = .66
  ) +
  ggplot2::geom_point(
    data = projected_points[projected_points$point_type == "ACE laboratories (18)", ],
    ggplot2::aes(x = same_sign_r, y = opposite_sign_r),
    shape = 17, size = 3.4, colour = "grey15", show.legend = FALSE
  ) +
  ggplot2::geom_point(
    data = projected_points[projected_points$point_type == "ACE laboratories (18)", ],
    ggplot2::aes(x = same_sign_r, y = opposite_sign_r,
                 colour = direction, shape = point_type),
    size = 2.65, alpha = 1
  ) +
  ggplot2::scale_fill_gradient2(
    low = "#D55E00", mid = "white", high = "#0072B2",
    midpoint = 0, na.value = "white", guide = "none"
  ) +
  ggplot2::scale_colour_manual(
    values = projection_palette, guide = "none"
  ) +
  ggplot2::scale_shape_manual(
    values = c("Other datasets (326)" = 16, "ACE laboratories (18)" = 17),
    breaks = c("Other datasets (326)", "ACE laboratories (18)"),
    guide = ggplot2::guide_legend(
      override.aes = list(
        shape = c(21, 24), fill = "white", colour = "grey15",
        size = c(2.3, 2.8), stroke = 0.75, alpha = 1
      )
    )
  ) +
  ggplot2::scale_x_continuous(
    breaks = c(-.8, -.4, 0, .4, .8),
    labels = c("−.8", "−.4", "0", ".4", ".8")
  ) +
  ggplot2::scale_y_continuous(
    breaks = c(-.2, 0, .4, .8),
    labels = c("−.2", "0", ".4", ".8")
  ) +
  ggplot2::coord_equal(xlim = c(right_x_min, 1.01), ylim = c(-.35, 1.02), expand = FALSE) +
  ggplot2::labs(
    tag = "A",
    x = expression("Projected mean same-sign correlation (" * italic(r)[s] * ")"),
    y = expression("Projected mean opposite-sign correlation (" * italic(r)[o] * ")"),
    shape = NULL
  ) +
  plot_theme(11) +
  ggplot2::theme(
    plot.tag = ggplot2::element_text(face = "bold", size = 13),
    legend.position = "bottom",
    legend.text = ggplot2::element_text(size = 9.8),
    plot.margin = ggplot2::margin(8, 10, 6, 8)
  )
