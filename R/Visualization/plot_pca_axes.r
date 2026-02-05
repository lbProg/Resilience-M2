plot_pca_axes <- function(pca, commu, n, expl_var = FALSE) {
  pca_data <- extract_pca_data(pca)

  variance <- pca_data$percent_var

  axis_labeller <- function(value) {
    list(paste(value[[1]], paste0("(", variance, " %)"), sep = " "))
  }

  pca_data$sites_scores |>
    mutate(date = commu$date) |>
    pivot_longer(2:(n + 1), names_to = "PC", values_to = "value") |>
    ggplot(aes(x = date, y = value)) +
    geom_line() +
    facet_wrap(
      ~ factor(PC, levels = paste0("PC", 1:n)),
      labeller = ifelse(expl_var, axis_labeller, "label_value")
    ) +
    labs(x = "Date", y = "Value") +
    theme_timeseries()
}