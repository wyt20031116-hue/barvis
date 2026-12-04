# barvis

**Bar-Based Visualizations of Treatment Ranking Probabilities in Network Meta-Analysis**

`barvis` is an R package for visualizing treatment ranking probabilities in network meta-analysis (NMA). It provides two bar-based visualizations, ridgeline and violin plots, alongside conventional rankograms and stacked bar charts. All four methods are implemented using `ggplot2` and return ggplot objects that can be further customized.

The package is currently under development.

## Installation

Install the development version from GitHub:

```r
# install.packages("remotes")
remotes::install_github("wyt20031116-hue/barvis", upgrade = "never")
library(barvis)
```

While the repository is private, installation requires repository access and GitHub authentication.

## Input data

The recommended input is a numeric ranking probability matrix with treatments in rows and ranks in columns. For a network of J treatments, the matrix must have J rows and J columns. Row names identify treatments, and columns must be ordered from rank 1 (best) to rank J (worst). Probabilities must lie between 0 and 1, with each row and column summing to 1 within numerical tolerance.

For example:

```r
P <- matrix(
  c(0.6, 0.3, 0.1,
    0.3, 0.4, 0.3,
    0.1, 0.3, 0.6),
  nrow = 3,
  byrow = TRUE,
  dimnames = list(c("A", "B", "C"), c("1", "2", "3"))
)
P
```

```text
    1   2   3
A 0.6 0.3 0.1
B 0.3 0.4 0.3
C 0.1 0.3 0.6
```

Alternatively, a long-format data frame with columns `treatment`, `rank`, and `prob` is accepted.

## Visualization methods

### Bar-based ridgeline plot

Probability bars are arranged along treatment-specific baselines. Bar heights represent ranking probabilities.

```r
ridge_bar(P)
```

### Bar-based violin plot

Probability bars are mirrored around treatment-specific centerlines. The distance from the centerline to either end of a bar represents its ranking probability.

```r
violin_bar(P)
```

### Rankograms

Ranking probabilities for each treatment are displayed in separate panels using a Trellis display (faceting).

```r
rankogram(P)
```

### Stacked bar chart

Treatment ranking probabilities are stacked within each rank.

```r
stacked_bar(P)
```

## Customization

### Treatment order

By default, treatments follow the order of the input matrix rows (or their first appearance in a data frame). A custom order can be supplied to all four functions.

```r
ridge_bar(P, order = c("C", "A", "B"))
```

### Spacing

For ridgeline and violin plots, `spacing` controls the distance between adjacent baselines or centerlines. If omitted, spacing is calculated from the ranking probabilities to avoid overlapping bars. Smaller user-specified values allow overlap for more compact displays.

```r
ridge_bar(P, spacing = 0.4)
violin_bar(P, spacing = 1.0)
```

### Colors

By default, 34 colors from the Polychrome Palette36 are used, excluding the first two colors. Custom colors can be supplied as a character vector of valid R colors. Colors are assigned in treatment order and recycled with a warning if there are too few colors.

```r
my_colors <- c("#66C2A5", "#FC8D62", "#8DA0CB")

ridge_bar(P, colors = my_colors)
violin_bar(P, colors = my_colors)
```

### Treatment labels

The font size of treatment labels can be adjusted in ridgeline and violin plots. Violin plots also allow label rotation, which is useful for long treatment names or large networks.

```r
ridge_bar(P, label_size = 12)
violin_bar(P, label_size = 12, label_angle = 45)
```

### Rankogram layout

The number of rows or columns in the faceted display can be specified.

```r
rankogram(P, nrow = 1)
```

### Function parameters

| Parameter | `ridge_bar()` | `violin_bar()` | `rankogram()` | `stacked_bar()` |
|---|:---:|:---:|:---:|:---:|
| `data` | Yes | Yes | Yes | Yes |
| `order` | Yes | Yes | Yes | Yes |
| `colors` | Yes | Yes | Yes | Yes |
| `spacing` | Yes | Yes | — | — |
| `label_size` | Yes | Yes | — | — |
| `label_angle` | — | Yes | — | — |
| `nrow`, `ncol` | — | — | Yes | — |

## Using barvis with gemtc

Ranking probabilities obtained from a fitted `gemtc` model can be used directly after conversion to a numeric matrix. For example, given a fitted NMA result named `result`:

```r
P <- as.matrix(gemtc::rank.probability(
  result,
  preferredDirection = 1
))

ridge_bar(P)
violin_bar(P)
```

Set `preferredDirection` according to the outcome and the direction of a favorable treatment effect. The `barvis` package visualizes ranking probabilities; it does not fit NMA models or perform posterior inference. The `gemtc` package is not required to use `barvis` with an existing probability matrix.

## Further customization and export

All four plotting functions return ggplot objects, allowing further customization using `ggplot2`.

```r
p <- stacked_bar(P) +
  ggplot2::theme(legend.position = "bottom")

p

ggplot2::ggsave(
  filename = "stacked_bar.pdf",
  plot = p,
  width = 10,
  height = 6,
  units = "in"
)
```

## Documentation

Function documentation is available in R:

```r
?ridge_bar
?violin_bar
?rankogram
?stacked_bar
```

## Authors

- Yutong Wu
- Audrey Béliveau
- Matthias Schonlau

## License

To be determined.
