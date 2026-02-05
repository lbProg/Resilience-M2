plot_pca <- function(
  pca,
  community_table,
  time,
  time_grouping,
  ax_1 = "PC1",
  ax_2 = "PC2",
  ...
) {
  pca_data <- extract_pca_data(
    pca,
    scaling = 1
  )

  pca_data$sites_scores <- pca_data$sites_scores |>
    mutate(date = community_table$date)

  pca_data$species_scores <- as.data.frame(pca_data$species_scores) |>
    left_join(best_taxo |> select(id, best_taxo), by = join_by(species == id))

  pca_var <- pca_data$percent_var

  ggplot() +
    geom_point(
      data = pca_data$sites_scores,
      aes(
        x = !!sym(ax_1),
        y = !!sym(ax_2),
        color = as.factor(time_grouping(date, ..., locale = "en_US"))
      ),
      size = 2
    ) +
    geom_segment(
      data = pca_data$species_scores,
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
      data = pca_data$species_scores,
      aes(x = !!sym(ax_1), y = !!sym(ax_2), label = best_taxo),
      color = "red",
      size = 3
    ) +
    scale_color_viridis_d() +
    labs(
      x = paste0(ax_1, " (", pca_var[as.integer(substr(ax_1, 3, 3))], " %)"),
      y = paste0(ax_2, " (", pca_var[as.integer(substr(ax_2, 3, 3))], " %)"),
      color = time
    ) +
    theme_classic()
}