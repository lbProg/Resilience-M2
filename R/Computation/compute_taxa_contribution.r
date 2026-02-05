compute_taxa_contribution <- function(community) {
  community |>
    pivot_longer(cols = -date, names_to = "taxo_id", values_to = "abundance") |>
    group_by(date) |>
    mutate(relative_abund = abundance / sum(abundance)) |>
    group_by(taxo_id) |>
    mutate(
      percent_zero = (mean(abundance == 0)) * 100,
      percent_abund = (sum(abundance) / sum(community[-1])) * 100,
      percent_abund_relative = mean(relative_abund) * 100
    ) |>
    ungroup() |>
    group_by(taxo_id) |>
    summarize(across(c(percent_zero, percent_abund, percent_abund_relative), mean))
}