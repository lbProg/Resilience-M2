plot_relative_abundances <- function(data, time_grouping_str) {
  ggplot(data, aes(x = time_grouping, y = abundance)) +
    geom_bar(
      aes(fill = superior_group),
      stat = "identity",
      position = position_fill()
    ) +
    scale_x_continuous(expand = c(0, 0)) +
    scale_y_continuous(expand = c(0, 0)) +
    scale_fill_manual(values = iwanthue(length(unique(data$superior_group)))) +
    labs(
      x = time_grouping_str,
      y = "Relative abundance",
      fill = "Superior group"
    ) +
    theme_bw()
}