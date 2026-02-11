theme_timeseries <- function(breaks = "2 years", labels = "%Y", angle = 65) {
  list(
    theme_bw(),
    scale_x_date(date_breaks = breaks, date_label = labels),
    theme(axis.text.x = element_text(angle = angle, vjust = 0.5))
  )
}