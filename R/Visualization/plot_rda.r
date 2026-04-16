plot_rda <- function(
  rda,
  legend = NULL,
  color = NULL,
  ax_1 = "RDA1",
  ax_2 = "RDA2",
  scaling = 1,
  min_goodness = 0,
  label_size = 3,
  show_species = TRUE,
  centroids = FALSE
) {
  rda_data <- rda

  ggplot() +
    geom_point(
      data = rda_data$sites_scores,
      aes(
        x = !!sym(ax_1),
        y = !!sym(ax_2),
        color = color
      )
    ) +
    {
      if (show_species) {
        geom_segment(
          data = rda_data$species_scores,
          aes(
            x = 0,
            y = 0,
            xend = !!sym(ax_1),
            yend = !!sym(ax_2)
          ),
          arrow = arrow(length = unit(.15, 'cm')),
          color = "red",
          lwd = 0.3,
        )
      }
    } +
    {
      if (centroids) {
        geom_point(
          data = rda_data$centroids,
          aes(x = RDA1, y = RDA2),
          color = "blue"
        )
      } else {
        geom_segment(
          data = rda_data$env_scores,
          aes(
            x = 0,
            y = 0,
            xend = !!sym(ax_1),
            yend = !!sym(ax_2)
          ),
          arrow = arrow(length = unit(.15, 'cm')),
          color = "blue",
          lwd = 0.3,
        )
      }
    } +
    {
      if (show_species) {
        geom_label_repel(
          data = rda_data$species_scores,
          aes(x = !!sym(ax_1), y = !!sym(ax_2), label = species),
          color = "red",
          size = label_size
        )
      }
    } +
    geom_label_repel(
      data = rda_data$env_scores,
      aes(
        x = !!sym(ax_1),
        y = !!sym(ax_2),
        label = env
      ),
      color = "blue",
      size = label_size
    ) +
    labs(
      x = paste0(
        ax_1,
        " (",
        rda_data$var_perc[as.integer(substr(ax_1, 4, nchar(ax_1)))],
        "%)"
      ),
      y = paste0(
        ax_2,
        " (",
        rda_data$var_perc[as.integer(substr(ax_2, 4, nchar(ax_2)))],
        "%)"
      ),
      color = legend,
      subtitle = paste0(
        "F = ",
        rda_data$F,
        "; p-value = ",
        rda_data$p_value,
        "; adjusted R² = ",
        rda_data$r_sq_adj
      )
    ) +
    theme_classic()
}