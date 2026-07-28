journal_theme <- function(base_size = 10) {
  ggplot2::theme_classic(base_size = base_size) +
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_line(
        colour = "grey90",
        linewidth = 0.3
      ),
      panel.grid.minor = ggplot2::element_blank(),
      axis.line.x = ggplot2::element_line(colour = "grey20"),
      axis.line.y = ggplot2::element_line(colour = "grey20"),
      axis.ticks = ggplot2::element_line(colour = "grey20"),
      axis.title.y = ggplot2::element_text(margin = ggplot2::margin(r = 8)),
      legend.position = "top",
      legend.justification = "left",
      legend.title = ggplot2::element_text(face = "bold"),
      legend.title.position = "top",
      legend.key.width = grid::unit(8, "pt"),
      plot.title = ggplot2::element_blank()
    )
}

plot_kappa_bars <- function(
  data,
  x,
  fill = NULL,
  facet = NULL,
  title,
  show_n = TRUE,
  ylim = c(-1, 1)
) {
  position <- ggplot2::position_dodge(width = 0.8)

  if (is.null(fill)) {
    plot <- ggplot2::ggplot(
      data,
      ggplot2::aes(x = .data[[x]], y = .data$quadratic_weighted_kappa)
    )
  } else {
    plot <- ggplot2::ggplot(
      data,
      ggplot2::aes(
        x = .data[[x]],
        y = .data$quadratic_weighted_kappa,
        fill = factor(.data[[fill]]),
        group = factor(.data[[fill]])
      )
    )
  }

  plot <- plot +
    ggplot2::geom_col(position = position) +
    ggplot2::geom_errorbar(
      ggplot2::aes(
        ymin = .data$kappa_lower,
        ymax = .data$kappa_upper
      ),
      width = 0.2,
      position = position
    ) +
    ggplot2::coord_cartesian(ylim = ylim) +
    ggplot2::labs(
      title = title,
      x = NULL,
      y = "Quadratic-weighted kappa",
      fill = NULL
    ) +
    ggplot2::theme_minimal()

  if (show_n) {
    plot <- plot +
      ggplot2::geom_text(
        ggplot2::aes(
          y = pmin(.data$kappa_upper + 0.04, 1),
          label = paste0("n=", .data$n_eligible)
        ),
        position = position,
        size = 3
      )
  }

  if (!is.null(facet)) {
    plot <- plot + ggplot2::facet_wrap(stats::as.formula(paste("~", facet)))
  }

  plot
}
