#' Bar-Based Rankograms
#'
#' Visualizes posterior treatment ranking probabilities
#' in separate panels for each treatment.
#'
#' @param data A numeric matrix of ranking probabilities,
#'   with treatments in rows and ranks in columns.
#'   Row names must specify treatment names, and columns
#'   must be arranged in increasing rank order.
#'   Alternatively, a data frame containing treatment,
#'   rank, and prob is accepted.
#' @param order A character vector specifying the treatment order.
#'   If NULL, the original treatment order is used.
#' @param colors A character vector of valid R colors.
#'   If NULL, 34 colors from the Polychrome Palette36
#'   are used, excluding the first two colors.
#'   Colors are recycled with a warning if insufficient.
#' @param nrow Number of rows in the faceted display.
#' @param ncol Number of columns in the faceted display.
#'
#' @return A ggplot object.
#' @export

rankogram <- function(
    data,
    order = NULL,
    colors = NULL,
    nrow = NULL,
    ncol = NULL
) {

  # Data preparation
  plot_data <- prepare_data(data, order)

  # Shared graphical components
  base_plot <- base_rank_plot(
    plot_data,
    colors
  )

  # Core Grammar of Graphics construction
  p <- base_plot +
    ggplot2::geom_col(
      position = "identity",
      width = 0.9,
      alpha = 0.75,
      colour = "black",
      linewidth = 0.20
    ) +
    ggplot2::facet_wrap(
      ~ treatment,
      nrow = nrow,
      ncol = ncol,
      strip.position = "bottom",
      labeller = ggplot2::label_wrap_gen(width = 15)
    ) +

    # Appearance
    ggplot2::theme(
      legend.position = "none",
      panel.spacing.x = grid::unit(0.30, "lines"),
      strip.placement = "outside",
      strip.background = ggplot2::element_blank(),
      strip.text.x.bottom = ggplot2::element_text(
        size = 15,
        colour = "black"
      )
    )

  return(p)
}
