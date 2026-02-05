plot_rda <- function(
  rda,
  community_table,
  time,
  time_grouping,
  ax_1 = "RDA1",
  ax_2 = "RDA2",
  min_goodness = 0,
  label_size = 3,
  ...
) {
  rda_data <- extract_rda_data(
    rda,
    scaling = 1,
    select_spe = which(goodness(rda)[, 2] >= min_goodness)
  )

  rda_data$site_scores <- as.data.frame(rda_data$site_scores) |>
    mutate(date = community_table$date)

  rda_data$species_scores <- as.data.frame(rda_data$species_scores) |>
    mutate(id = rownames(rda_data$species_scores)) |>
    left_join(best_taxo |> select(id, best_taxo), by = join_by(id))

  ggplot() +
    geom_point(
      data = rda_data$site_scores,
      aes(
        x = !!sym(ax_1),
        y = !!sym(ax_2),
        color = as.factor(time_grouping(date, ..., locale = "en_US"))
      )
    ) +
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
    ) +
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
    ) +
    geom_label_repel(
      data = rda_data$species_scores,
      aes(x = !!sym(ax_1), y = !!sym(ax_2), label = best_taxo),
      color = "red",
      size = label_size
    ) +
    geom_label_repel(
      data = rda_data$env_scores,
      aes(x = !!sym(ax_1), y = !!sym(ax_2), label = rownames(rda_data$env_scores)),
      color = "blue",
      size = label_size
    ) +
    labs(
      x = paste0(ax_1, " (", rda_data$var_perc[1], "%)"),
      y = paste0(ax_2, " (", rda_data$var_perc[2], "%)"),
      subtitle = paste0(
        "F = ",
        rda_data$F,
        "; p-value = ",
        rda_data$p_value,
        "; adjusted R² = ",
        rda_data$r_sq_adj
      )
    ) +
    scale_color_viridis_d() +
    labs(color = time) +
    theme_test()
}