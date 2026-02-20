make_community_table <- function(data, taxo_column) {
  data |>
    select(date, !!sym(taxo_column), abundance) |>
    mutate(taxo = as.character(!!sym(taxo_column))) |>
    group_by(date, taxo) |>
    summarize(across(abundance, sum)) |>
    pivot_wider(names_from = taxo, values_from = abundance, values_fill = 0) |>
    ungroup()
}