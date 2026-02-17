make_community_table <- function(data, taxo_column) {
  data |>
    select(date, sample_no, quality_flag, !!sym(taxo_column), value) |>
    mutate(taxo = as.character(!!sym(taxo_column))) |>
    group_by(date, sample_no, quality_flag, taxo) |>
    summarize(across(value, sum)) |>
    pivot_wider(names_from = taxo, values_from = value, values_fill = 0) |>
    ungroup()
}