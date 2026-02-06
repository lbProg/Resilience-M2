clean_gravelines_data <- function(df) {
  df |>
    select(
      SDATE:VALUE,
      Kingdom,
      Phylum,
      Class,
      Order,
      Family,
      Genus,
      Species
    ) |>
    rename(
      date = SDATE,
      sample_no = SMPNO,
      taxo_id = SPECI,
      unit = MUNIT,
      quality_flag = VFLAG,
      value = VALUE
    ) |>
    mutate(
      date = as.Date(as.character(date), format = "%Y%m%d"),
      taxo_id = as.character(taxo_id)
    )
}