plot_pca_axes <- function(pca, commu, n) {
  extract_pca_data(pca)$sites_scores |>
    mutate(date = commu$date) |>
    pivot_longer(c(2:(n + 1)), names_to = "PC", values_to = "value") |>
    ggplot(aes(x = date, y = value)) +
    geom_line() +
    scale_x_date(date_breaks = "2 years", date_labels = "%y") +
    facet_wrap(vars(PC)) +
    theme_bw()
}