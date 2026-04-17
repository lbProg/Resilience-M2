plot_venn_varpart <- function(varpart, radius = 1, txt_size = 7) {
  parts <- round(pmax(0, varpart$part$indfract$Adj.R.squared), 2)

  ggplot() +
    geom_circle(
      aes(x0 = 0, y0 = 0, r = radius),
      fill = "lightgreen",
      alpha = 0.6
    ) +
    geom_circle(
      aes(x0 = radius, y0 = 0, r = radius),
      fill = "skyblue",
      alpha = 0.6
    ) +
    # geom_circle(
    #   aes(x0 = radius / 2, y0 = radius * sqrt(3) / 2, r = radius),
    #   fill = "yellow",
    #   alpha = 0.6
    # ) +
    geom_circle(aes(x0 = 0, y0 = 0, r = 1)) +
    geom_circle(aes(x0 = 1, y0 = 0, r = 1)) +
    annotate("text", x = -0.3, y = 0, label = parts[1], size = txt_size) +
    annotate(
      "text",
      x = radius + 0.3,
      y = 0,
      label = parts[2],
      size = txt_size
    ) +
    annotate("text", x = radius / 2, y = 0, label = parts[3], size = txt_size) +
    annotate(
      "text",
      x = 2,
      y = -1.2,
      label = paste0("Residuals = ", parts[4]),
      size = txt_size,
      hjust = "right"
    ) +
    annotate(
      "text",
      x = 0,
      y = radius + 0.1,
      label = "Phyto",
      size = txt_size
    ) +
    annotate(
      "text",
      x = radius,
      y = radius + 0.1,
      label = "Env",
      size = txt_size
    ) +
    coord_fixed() +
    theme_void()
}