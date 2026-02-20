clean_gravelines_data <- function(
  df,
  complete_taxo = FALSE,
  good_quality = TRUE
) {
  df <- df |>
    select(
      SDATE:VALUE,
      Kingdom,
      Subkingdom,
      Infrakingdom,
      Phylum,
      Subphylum,
      Infraphylum,
      Parvphylum,
      Gigaclass,
      Superclass,
      Class,
      Subclass,
      Infraclass,
      Subterclass,
      Superorder,
      Order,
      Suborder,
      Infraorder,
      Parvorder,
      Section,
      Subsection,
      Superfamily,
      Family,
      Subfamily,
      Tribe,
      Genus,
      Subgenus,
      Species,
      Forma
    ) |>
    rename(
      date = SDATE,
      sample_no = SMPNO,
      taxo_id = SPECI,
      unit = MUNIT,
      quality_flag = VFLAG,
      abundance = VALUE
    ) |>
    mutate(
      date = as.Date(as.character(date), format = "%Y%m%d"),
      taxo_id = as.character(taxo_id)
    )

  if (!complete_taxo) {
    df <- df |>
      select(
        date:abundance,
        Kingdom,
        Phylum,
        Class,
        Order,
        Family,
        Genus,
        Species
      )
  }

  if (good_quality) {
    df <- df |>
      filter(quality_flag == "A")
  }

  df
}