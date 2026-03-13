theme_timeseries <- function(
  breaks = "2 years",
  labels = "%Y",
  angle = 65,
  limits = as.Date(c("1998-01-01", "2024-12-01")),
  ...
) {
  list(
    scale_x_date(
      date_breaks = breaks,
      date_label = labels,
      limits = limits,
      ...
    ),
    theme(axis.text.x = element_text(angle = angle, vjust = 0.5))
  )
}