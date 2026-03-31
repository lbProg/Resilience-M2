select_holoplankton <- function(data) {
  data |>
    select(
    date,
    any_of(
      gravelines_zoo |>
        filter(lifecycle == "Holoplanktonic") |>
        pull(superior_group)
    )
  )
}

select_meroplankton <- function(data) {
  data |>
    select(
    date,
    any_of(
      gravelines_zoo |>
        filter(lifecycle == "Meroplanktonic") |>
        pull(superior_group)
    )
  )
}