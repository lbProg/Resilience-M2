regularize_daily <- function(community) {
  daily_ts <- community |>
    mutate(
      tot_day = interval(min(date), date) %/% days(1),
      .before = everything()
    ) |>
    select(-date)

  regularized_daily_ts <- regul(
    daily_ts$tot_day,
    daily_ts[-1],
    n = max(daily_ts$tot_day),
    units = "days",
    frequency = 1
  )

  data.frame(
    tot_day = regularized_daily_ts$x
  ) |>
    cbind(pastecs::extract(
      regularized_daily_ts,
      series = colnames(daily_ts[-1])
    )) |>
    mutate(
      date = as.Date("1998-01-01") + days(tot_day),
      .before = tot_day
    ) |>
    select(-tot_day)
}