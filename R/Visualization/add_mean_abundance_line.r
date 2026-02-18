add_mean_abundance_line <- function(plot) {
  # Compute the mean total abundance between all the samples in the same time unit

  data <- plot$data |>
    group_by(time_grouping) |>
    summarize(across(abundance, mean)) |>
    mutate(abundance = abundance**(1 / 4))

  plot +
    geom_line(
      data = data,
      aes(x = time_grouping, y = abundance / max(abundance)),
      linewidth = 0.75
    ) +
    scale_y_continuous(
      expand = c(0, 0),
      sec.axis = sec_axis(
        ~ . * max(data$abundance),
        name = "Mean abundance^(1/4)"
      )
    )
}