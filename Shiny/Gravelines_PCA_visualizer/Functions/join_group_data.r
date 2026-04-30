join_group_data <- function(data, groups, remove = TRUE) {
  data <- data |>
    left_join(groups) |>
    filter(superior_group != ifelse(remove, "REMOVE", "AAA")) |>
    group_by(date, superior_group) |>
    mutate(across(abundance, mean))

  data
}