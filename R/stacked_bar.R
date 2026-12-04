#' Stacked Bar Chart of Ranking Probabilities
#'
#' Visualizes posterior treatment ranking probabilities
#' using stacked probability bars for each rank.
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
#'
#' @return A ggplot object.
#' @export

stacked_bar <- function(
    data,
    order = NULL,
    colors = NULL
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
      position = "stack",
      width = 0.9,
      alpha = 0.75,
      colour = "black",
      linewidth = 0.15
    )

  return(p)
}
