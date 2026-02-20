plot_pca <- function(
  pca,
  grouping_str,
  grouping,
  ax_1 = "PC1",
  ax_2 = "PC2"
) {

  pca_var <- pca$percent_var

  ggplot() +
    geom_point(
      data = pca$sites_scores,
      aes(
        x = !!sym(ax_1),
        y = !!sym(ax_2),
        color = as.factor(grouping)
      ),
      size = 2
    ) +
    geom_segment(
      data = pca$species_scores,
      aes(
        x = 0,
        y = 0,
        xend = !!sym(ax_1),
        yend = !!sym(ax_2)
      ),
      arrow = arrow(length = unit(.15, 'cm')),
      color = "red",
      lwd = 0.3,
    ) +
    geom_label_repel(
      data = pca$species_scores,
      aes(x = !!sym(ax_1), y = !!sym(ax_2), label = species),
      color = "red",
      size = 3
    ) +
    coord_fixed() +
    labs(
      x = paste0(
        ax_1,
        " (",
        pca_var[as.integer(substr(ax_1, 3, nchar(ax_1)))],
        " %)"
      ),
      y = paste0(
        ax_2,
        " (",
        pca_var[as.integer(substr(ax_2, 3, nchar(ax_2)))],
        " %)"
      ),
      color = grouping_str
    ) +
    theme_classic()
}