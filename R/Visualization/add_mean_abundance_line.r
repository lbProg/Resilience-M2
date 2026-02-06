add_mean_abundance_line <- function(plot, additional_groups = "") {
  # Compute the mean total abundance between all the samples in the same time unit

  data <- plot$data |>
    group_by(time_unit, !!sym(additional_groups)) |>
    summarize(across(value, mean))

  plot +
    geom_line(
      data = data,
      aes(x = time_unit, y = value / max(value)),
      linewidth = 0.75
    ) +
    scale_y_continuous(
      expand = c(0, 0),
      sec.axis = sec_axis(
        ~ . * max(data$value),
        name = "Mean abundance"
      )
    )
}