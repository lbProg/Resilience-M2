regularize_monthly <- function(community) {
  monthly_ts <- community |>
    group_by(year = year(date), month = month(date)) |>
    summarize(across(everything(), mean)) |>
    ungroup() |>
    mutate(
      tot_month = month(date) + (year(date) - min(year(date))) * 12,
      .before = everything()
    ) |>
    select(-c(year, month, date))

  regularized_monthly_ts <- regul(
    monthly_ts$tot_month,
    monthly_ts[-1],
    n = max(monthly_ts$tot_month),
    units = "months",
    frequency = 1
  )

  data.frame(
    tot_month = regularized_monthly_ts$x
  ) |>
    cbind(pastecs::extract(
      regularized_monthly_ts,
      series = colnames(monthly_ts[-1])
    )) |>
    mutate(
      date = min(floor_date(community$date, "month")) + months(tot_month - 1),
      .before = tot_month
    ) |>
    select(-tot_month)
}