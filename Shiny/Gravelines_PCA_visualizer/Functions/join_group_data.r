join_group_data <- function(data, groups) {
  data <- data |>
    left_join(groups) |>
    filter(superior_group != "REMOVE") |>
    group_by(date, superior_group) |>
    mutate(across(abundance, mean))

  data
}