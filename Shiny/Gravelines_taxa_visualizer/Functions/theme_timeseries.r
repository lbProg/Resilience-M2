theme_timeseries <- function(breaks = "2 years", labels = "%Y", angle = 65) {
  list(
    theme_bw(),
    scale_x_date(
      date_breaks = breaks,
      date_label = labels,
      limits = as.Date(c("1998-01-01", "2025-01-01")),
      expand = c(0, 0)
    ),
    theme(axis.text.x = element_text(angle = angle, vjust = 0.5))
  )
}