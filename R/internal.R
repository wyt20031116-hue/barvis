resolve_palette <- function(n, colors = NULL) {

  # Use default colors if not specified
  if (is.null(colors)) {
    colors <- Polychrome::palette36.colors(36)[-c(1, 2)]
  }

  # Validate colors
  if (!is.character(colors) ||
      length(colors) == 0L ||
      anyNA(colors)) {
    stop(
      "colors must be a non-empty character vector.",
      call. = FALSE
    )
  }

  tryCatch(
    grDevices::col2rgb(colors),
    error = function(e) {
      stop("Invalid colors.", call. = FALSE)
    }
  )

  # Recycle colors if insufficient
  if (n > length(colors)) {
    warning(
      "Not enough colors. Colors will be recycled.",
      call. = FALSE
    )
  }

  rep(colors, length.out = n)
}

# Validate NMA ranking probability data
validate_data <- function(data, tol = 1e-6) {

  # 1. Check data type
  if (!is.data.frame(data) || nrow(data) == 0L) {
    stop("data must be a non-empty data frame.",
         call. = FALSE)
  }

  # 2. Check required columns
  required_cols <- c("treatment", "rank", "prob")

  if (!all(required_cols %in% names(data))) {
    stop("data must contain treatment, rank, and prob columns.",
         call. = FALSE)
  }

  # 3. Check treatment names
  if (!(is.character(data$treatment) ||
        is.factor(data$treatment)) ||
      anyNA(data$treatment) ||
      any(trimws(as.character(data$treatment)) == "")) {
    stop("Treatment names must be non-missing and non-empty.",
         call. = FALSE)
  }

  # 4. Number of treatments
  J <- length(unique(data$treatment))

  # 5. Check ranks
  if (!is.numeric(data$rank) ||
      anyNA(data$rank) ||
      any(!data$rank %in% seq_len(J))) {
    stop("Ranks must be integers from 1 to the number of treatments.",
         call. = FALSE)
  }

  # 6. Check probabilities
  if (!is.numeric(data$prob) ||
      any(!is.finite(data$prob)) ||
      any(data$prob < 0 | data$prob > 1)) {
    stop("Probabilities must be numeric and between 0 and 1.",
         call. = FALSE)
  }

  # 7. Check duplicate treatment-rank pairs
  if (anyDuplicated(data[c("treatment", "rank")]) > 0L) {
    stop("Duplicate treatment-rank combinations are not allowed.",
         call. = FALSE)
  }

  # 8. Check completeness
  if (nrow(data) != J^2) {
    stop("Each treatment must have a probability for every rank.",
         call. = FALSE)
  }

  # 9. Check probability sums by treatment
  treatment_sums <- tapply(
    data$prob,
    as.character(data$treatment),
    sum
  )

  if (any(abs(treatment_sums - 1) > tol)) {
    stop("Probabilities must sum to 1 for each treatment.",
         call. = FALSE)
  }

  # 10. Check probability sums by rank
  rank_sums <- tapply(
    data$prob,
    data$rank,
    sum
  )

  if (any(abs(rank_sums - 1) > tol)) {
    stop("Probabilities must sum to 1 for each rank.",
         call. = FALSE)
  }

  invisible(TRUE)
}



prepare_data <- function(data, order = NULL) {

  # Convert matrix to long-format data frame
  if (is.matrix(data)) {

    if (!is.numeric(data) || nrow(data) == 0L ||
        nrow(data) != ncol(data)) {
      stop(
        "Input must be a non-empty square numeric matrix.",
        call. = FALSE
      )
    }

    if (is.null(rownames(data))) {
      stop(
        "Matrix row names must specify treatment names.",
        call. = FALSE
      )
    }

    J <- nrow(data)

    data <- data.frame(
      treatment = rep(rownames(data), each = J),
      rank = rep(seq_len(J), times = J),
      prob = as.vector(t(data))
    )
  }

  # Validate input data
  validate_data(data)

  # Extract treatment names
  treatments <- unique(as.character(data$treatment))

  # Determine treatment order
  if (is.null(order)) {
    order <- treatments
  } else {
    if (!is.character(order) ||
        anyNA(order) ||
        anyDuplicated(order) > 0L ||
        !setequal(order, treatments)) {
      stop(
        "order must contain each treatment name exactly once.",
        call. = FALSE
      )
    }
  }

  # Convert treatment to factor
  data$treatment <- factor(
    data$treatment,
    levels = order
  )

  # Create treatment index
  data$treatment_index <- as.integer(data$treatment)

  # Convert rank to factor
  data$rank_factor <- factor(
    data$rank,
    levels = seq_len(length(treatments))
  )

  return(data)
}




prepare_guides <- function(spacing, type) {

  # Validate spacing
  if (!is.numeric(spacing) ||
      length(spacing) != 1L ||
      !is.finite(spacing) ||
      spacing <= 0) {
    stop(
      "spacing must be a positive number.",
      call. = FALSE
    )
  }

  # Determine plot type
  type <- match.arg(
    type,
    c("ridge", "violin")
  )

  # Fixed number of guides
  n_guides <- if (type == "ridge") 4L else 9L

  # Calculate guide spacing
  step <- spacing / (n_guides + 1L)

  list(
    spacing = spacing,
    n_guides = n_guides,
    step = step,
    offsets = seq_len(n_guides) * step
  )
}


prepare_arrows <- function(K) {

  # No adjacent treatment pair
  if (K < 2L) {
    return(NULL)
  }

  # Select the major arrow position
  major_pair <- floor(K / 2L)

  # Select the minor arrow position
  minor_pair <- max(2L, floor(K / 3L))

  # Avoid indexing beyond the available pairs
  minor_pair <- min(minor_pair, K - 1L)

  # Avoid placing both annotations in the same gap
  if (minor_pair == major_pair && K > 2L) {
    minor_pair <- if (major_pair > 1L) {
      major_pair - 1L
    } else {
      major_pair + 1L
    }
  }

  list(
    major_pair = major_pair,
    minor_pair = minor_pair
  )
}



resolve_palette <- function(n, colors = NULL) {

  if (is.null(colors)) {
    colors <- Polychrome::palette36.colors(36)[-c(1, 2)]
  }

  if (!is.character(colors) ||
      length(colors) == 0L ||
      anyNA(colors)) {
    stop(
      "colors must be a non-empty character vector.",
      call. = FALSE
    )
  }

  tryCatch(
    grDevices::col2rgb(colors),
    error = function(e) {
      stop("Invalid colors.", call. = FALSE)
    }
  )

  if (n > length(colors)) {
    warning(
      "Not enough colors. Colors will be recycled.",
      call. = FALSE
    )
  }

  rep(colors, length.out = n)
}

probability_steps <- function(max_prob, step) {

  n <- max(
    0L,
    floor((max_prob - 1e-10) / step)
  )

  if (n == 0L) {
    return(numeric(0))
  }

  seq_len(n) * step
}




base_rank_plot <- function(plot_data, colors = NULL) {

  treatment_levels <- levels(plot_data$treatment)
  J <- length(treatment_levels)

  treatment_colors <- stats::setNames(
    resolve_palette(J, colors),
    treatment_levels
  )

  ggplot2::ggplot(
    plot_data,
    ggplot2::aes(
      x = rank_factor,
      y = prob,
      fill = treatment,
      group = treatment
    )
  ) +
    ggplot2::scale_x_discrete(
      drop = FALSE
    ) +
    ggplot2::scale_fill_manual(
      values = treatment_colors,
      breaks = treatment_levels,
      name = "Treatment",
      drop = FALSE
    ) +
    ggplot2::coord_cartesian(
      ylim = c(0, 1)
    ) +
    ggplot2::labs(
      x = "Rank (1 = best)",
      y = "Posterior ranking probability"
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(
        colour = "grey90",
        linewidth = 0.30
      ),
      axis.text = ggplot2::element_text(
        size = 15,
        colour = "black"
      ),
      axis.title = ggplot2::element_text(
        size = 17,
        colour = "black"
      )
    )
}


default_spacing <- function(plot_data, type) {

  type <- match.arg(type, c("ridge", "violin"))

  if (type == "ridge") {

    min_spacing <- max(plot_data$prob)

  } else {

    J <- length(levels(plot_data$treatment))

    P <- matrix(0, nrow = J, ncol = J)

    P[cbind(
      plot_data$treatment_index,
      plot_data$rank
    )] <- plot_data$prob

    if (J == 1L) {
      min_spacing <- 2 * max(P)
    } else {
      min_spacing <- max(
        P[-J, , drop = FALSE] +
          P[-1L, , drop = FALSE]
      )
    }
  }

  spacing <- floor(1.1 * min_spacing / 0.05) * 0.05

  # Preserve non-overlap
  if (spacing < min_spacing) {
    spacing <- ceiling(min_spacing / 0.05) * 0.05
  }

  spacing
}
