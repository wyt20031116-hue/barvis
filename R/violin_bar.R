#' Bar-Based Violin Plot
#'
#' Visualizes posterior treatment ranking probabilities
#' using mirrored probability bars arranged around
#' treatment-specific centerlines.
#'
#' @param data A numeric matrix of ranking probabilities,
#'   with treatments in rows and ranks in columns.
#'   Row names must specify treatment names, and columns
#'   must be arranged in increasing rank order.
#'   Alternatively, a data frame containing treatment,
#'   rank, and prob is accepted.
#' @param order A character vector specifying the treatment order.
#'   If NULL, the original treatment order is used.
#' @param spacing Distance between adjacent treatment centerlines.
#'   If NULL, spacing is automatically determined from the
#'   ranking probabilities to avoid overlapping bars.
#' @param colors A character vector of valid R colors.
#'   If NULL, the default Palette36 is used.
#'   Colors are assigned according to the treatment order
#'   and recycled with a warning if insufficient.
#' @param label_size Font size of treatment labels, in points.
#'   Defaults to 15.
#' @param label_angle Rotation angle of treatment labels,
#'   in degrees. Defaults to 0 (horizontal).
#'
#' @return A ggplot object.
#' @export

violin_bar <- function(
    data,
    order = NULL,
    spacing = NULL,
    colors = NULL,
    label_size = 15,
    label_angle = 0
) {
  # --------------------------------------------------
  # 1. Data preparation
  # --------------------------------------------------

  plot_data <- prepare_data(data, order)

  if (is.null(spacing)) spacing <- default_spacing(plot_data, "violin")

  treatment_labels <- levels(plot_data$treatment)
  J <- length(treatment_labels)

  guides <- prepare_guides(spacing, "violin")

  # Treatment-specific centerlines
  plot_data$treatment_pos <-
    plot_data$treatment_index * spacing

  centers <- seq_len(J) * spacing

  treatment_colors <- stats::setNames(
    resolve_palette(J, colors),
    treatment_labels
  )

  # --------------------------------------------------
  # 2. Core Grammar of Graphics construction
  # --------------------------------------------------

  p <- ggplot2::ggplot(
    plot_data,
    ggplot2::aes(
      x = prob,
      y = rank_factor,
      group = treatment,
      fill = treatment,
      nudge_x = treatment_pos
    )
  ) +
    ggplot2::geom_col(
      width = 1,
      orientation = "y",
      position = ggplot2::position_nudge(),
      alpha = 0.75,
      colour = "black",
      linewidth = 0.20
    ) +
    ggplot2::geom_col(
      ggplot2::aes(x = -prob),
      width = 1,
      orientation = "y",
      position = ggplot2::position_nudge(),
      alpha = 0.75,
      colour = "black",
      linewidth = 0.20
    ) +
    ggplot2::scale_y_discrete(
      limits = rev(levels(plot_data$rank_factor)),
      drop = FALSE
    ) +
    ggplot2::scale_x_continuous(
      breaks = centers,
      labels = treatment_labels
    ) +
    ggplot2::scale_fill_manual(
      values = treatment_colors,
      guide = "none",
      drop = FALSE
    )

  # --------------------------------------------------
  # 3. Auxiliary graphical layers
  # --------------------------------------------------

  # Centerline reference lines
  p <- p +
    ggplot2::geom_segment(
      data = data.frame(x = centers),
      mapping = ggplot2::aes(
        x = x,
        xend = x,
        y = 0.5,
        yend = J + 0.5
      ),
      inherit.aes = FALSE,
      colour = "black",
      linewidth = 0.20
    )

  # Probability guides between adjacent centerlines
  inside_guides <- as.vector(
    outer(
      centers[-J],
      guides$offsets,
      "+"
    )
  )

  # Maximum probabilities at the two outer treatments
  left_prob <- max(
    plot_data$prob[plot_data$treatment_index == 1L]
  )

  right_prob <- max(
    plot_data$prob[plot_data$treatment_index == J]
  )

  # Extend probability guides on both sides
  left_guides <- centers[1L] -
    probability_steps(left_prob, guides$step)

  right_guides <- centers[J] +
    probability_steps(right_prob, guides$step)

  violin_guides <- c(
    left_guides,
    inside_guides,
    right_guides
  )

  # Draw probability guides
  if (length(violin_guides) > 0L) {

    p <- p +
      ggplot2::annotate(
        "segment",
        x = violin_guides,
        xend = violin_guides,
        y = 0.5,
        yend = J + 0.5,
        colour = "grey30",
        alpha = 0.45,
        linewidth = 0.23,
        linetype = "longdash"
      )
  }

  # --------------------------------------------------
  # 4. Arrow annotations
  # --------------------------------------------------

  arrows <- prepare_arrows(J)

  if (!is.null(arrows)) {

    major_pair <- arrows$major_pair
    minor_pair <- arrows$minor_pair

    arrow_y <- J + 0.65
    label_y <- J + 0.85

    # Major arrow
    major <- data.frame(
      x = centers[major_pair],
      xend = centers[major_pair + 1L],
      y = arrow_y,
      yend = arrow_y
    )

    p <- p +
      ggplot2::geom_segment(
        data = major,
        mapping = ggplot2::aes(
          x = x, xend = xend,
          y = y, yend = yend
        ),
        inherit.aes = FALSE,
        arrow = grid::arrow(
          ends = "both",
          type = "closed",
          length = grid::unit(0.10, "cm")
        ),
        linewidth = 0.40
      ) +
      ggplot2::annotate(
        "text",
        x = mean(c(major$x, major$xend)),
        y = label_y,
        label = format(signif(spacing, 4), trim = TRUE),
        size = 4,
        vjust = 0
      )

    # Minor arrows
    if (J >= 3L) {

      minor_x <- centers[minor_pair] +
        c(4, 5) * guides$step

      minor <- data.frame(
        x = minor_x + c(-3, 3) * guides$step,
        xend = minor_x,
        y = arrow_y,
        yend = arrow_y
      )

      extensions <- data.frame(
        x = minor_x,
        y = J + 0.5,
        yend = arrow_y + 0.025
      )

      p <- p +
        ggplot2::geom_segment(
          data = extensions,
          mapping = ggplot2::aes(
            x = x, xend = x,
            y = y, yend = yend
          ),
          inherit.aes = FALSE,
          colour = "grey30",
          linewidth = 0.23,
          linetype = "longdash"
        ) +
        ggplot2::geom_segment(
          data = minor,
          mapping = ggplot2::aes(
            x = x, xend = xend,
            y = y, yend = yend
          ),
          inherit.aes = FALSE,
          arrow = grid::arrow(
            ends = "last",
            type = "closed",
            length = grid::unit(0.11, "cm")
          ),
          linewidth = 0.40
        ) +
        ggplot2::annotate(
          "text",
          x = mean(minor_x),
          y = label_y,
          label = format(
            signif(guides$step, 4),
            trim = TRUE
          ),
          size = 4,
          vjust = 0
        )
    }
  }

  # --------------------------------------------------
  # 5. Appearance
  # --------------------------------------------------

  p <- p +
    ggplot2::coord_cartesian(
      ylim = c(0.5, J + 1.2),
      expand = FALSE,
      clip = "on"
    ) +
    ggplot2::labs(
      x = NULL,
      y = "Rank (1 = best)"
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      panel.grid.major = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(
        size = label_size,
        angle = label_angle,
        hjust = if (label_angle == 0) 0.5 else 1,
        vjust = if (label_angle == 0) 0.5 else 1,
        colour = "black"
      ),
      axis.text.y = ggplot2::element_text(
        size = 15,
        colour = "black"
      ),
      axis.title.y = ggplot2::element_text(
        size = 17,
        colour = "black"
      ),
      plot.margin = ggplot2::margin(
        10, 16, 10, 10,
        unit = "pt"
      )
    )

  return(p)
}
