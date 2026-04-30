plot_venn_varpart <- function(
  varpart_obj,
  n_groups = 2,
  names = c("A", "B", "C"),
  radius = 1,
  txt_size = 7
) {
  print(varpart_obj$part$indfract$Adj.R.squared)

  parts <- pmax(0, varpart_obj$part$indfract$Adj.R.squared)

  print(parts)

  names_df <- data.frame(
    x = c(-radius, 2 * radius, radius / 2),
    y = c(-radius, -radius, 2 * radius),
    label = names,
    hjust = c(1, 0, 0.5)
  )

  varpart_plot <- ggplot() +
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
    geom_text(
      data = names_df,
      aes(x = x, y = y, label = label, hjust = hjust),
      size = txt_size
    ) +
    coord_fixed() +
    theme_void()

  # annotate(
  #         "text",
  #         x = radius,
  #         y = 2 * radius + 0.1,
  #         label = names[3],
  #         size = txt_size
  #       )

  # geom_circle(
  #         aes(x0 = radius / 2, y0 = radius * sqrt(3) / 2, r = radius),
  #         fill = "yellow",
  #         alpha = 0.6
  #       )

  varpart_plot
}