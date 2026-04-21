filter_gravelines_data <- function(
  data,
  remove_fish_samples = TRUE,
  remove_bad_quality = TRUE,
  bad_quality_threshold = 100,
  max_zeros_percent = 100,
  min_abund_contrib = 0,
  remove_taxa = c()
) {
  if (remove_fish_samples) {
    data <- data |>
      group_by(date) |>
      filter(!(all(superior_group %in% c("Fish_larva", "Decapod_larva")))) |>
      ungroup()
  }

  if (remove_bad_quality) {
    # Remove samples with a certain proportion of S flags
    data <- data |>
      group_by(date) |>
      filter((sum(quality_flag == "S") / n()) < bad_quality_threshold) |>
      ungroup()
      # filter(quality_flag == "A")
  }

  commu <- make_community_table(data, "superior_group")
  contrib <- compute_taxa_contribution(commu)

  data <- data |>
    left_join(contrib, by = join_by(superior_group == taxo_id)) |>
    filter(percent_zero < max_zeros_percent) |>
    filter(percent_abund_relative > min_abund_contrib) |>
    select(-c(percent_zero, percent_abund, percent_abund_relative))

  data <- data |>
    filter(!(superior_group %in% remove_taxa))

  data
}