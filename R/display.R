fmt_num <- function(x, digits = 2) formatC(x, format = "f", digits = digits)
fmt_pct <- function(x) {
  stopifnot(all(is.finite(x)))
  vapply(x, function(value) {
    pct <- 100 * value
    paste0(fmt_num(pct, if (abs(pct) > 0 && abs(pct) < 1) 1 else 0), "%")
  }, character(1), USE.NAMES = FALSE)
}
fmt_r <- function(x, digits = 2) sub("^0\\.", ".", sub("^-0\\.", "−.", fmt_num(x, digits)))
fmt_iqr <- function(x, digits = 2) paste(fmt_num(quantile(x, c(.25, .75)), digits), collapse = "–")
fmt_range <- function(x, digits = 2) paste(fmt_num(range(x), digits), collapse = "–")

write_table <- function(x, name) {
  write.csv(x, file.path("outputs/tables", paste0(name, ".csv")),
            row.names = FALSE, na = "", fileEncoding = "UTF-8")
}

save_plot <- function(plot, path, width, height) {
  ggplot2::ggsave(path, plot, width = width, height = height, units = "in",
                dpi = 300, device = ragg::agg_png, background = "white")
}

plot_theme <- function(base_size = 10) {
  ggplot2::theme_classic(base_size = base_size) +
    ggplot2::theme(panel.background = ggplot2::element_rect(fill = "white", colour = NA),
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      axis.text = ggplot2::element_text(colour = "black"),
      axis.title = ggplot2::element_text(colour = "black"),
      legend.position = "bottom", legend.title = ggplot2::element_blank(),
      plot.margin = ggplot2::margin(8, 12, 8, 8))
}

save_two_panel <- function(left, right, path, width, height) {
  ragg::agg_png(path, width = width, height = height, units = "in", res = 300,
                background = "white")
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(1, 2, widths = grid::unit(c(1.03, 0.97), "null"))))
  print(left, vp = grid::viewport(layout.pos.row = 1, layout.pos.col = 1))
  print(right, vp = grid::viewport(layout.pos.row = 1, layout.pos.col = 2))
  grid::popViewport(); invisible(dev.off())
}
