library(bslib)
library(dplyr)
library(ggplot2)
library(lubridate)
library(shiny)
library(tibble)
library(tidyr)

sapply(list.files("./Functions", full.names = TRUE), source)

phyto <- read.csv("./Data/gravelines_phyto.csv")
zoo <- read.csv("./Data/gravelines_zoo.csv")
phyto <- clean_gravelines_data(phyto, complete_taxo = TRUE)
zoo <- clean_gravelines_data(zoo, complete_taxo = TRUE)

best_taxo <- data.frame(
  id = unique(c(phyto$taxo_id, zoo$taxo_id))
) |>
  left_join(
    rbind(phyto, zoo),
    by = join_by(id == taxo_id),
    multiple = "first"
  ) |>
  rowwise() |>
  mutate(
    best_taxo = {
      vals <- c_across(Kingdom:Species)
      non_na_vals <- vals[!is.na(vals)]
      if (length(non_na_vals) == 0) NA else tail(non_na_vals, 1)
    }
  ) |>
  ungroup() |>
  select(id, best_taxo) |>
  mutate(unique_name = paste0(best_taxo, " (", id, ")"))


# Phytoplankton
phyto_commu <- make_community_table(phyto, "taxo_id")

phyto_species <- phyto |>
  group_by(taxo_id) |>
  summarize() |>
  left_join(best_taxo, by = join_by(taxo_id == id))

phyto_commu_named <- phyto_commu |>
  rename(!!!phyto_species |> select(unique_name, taxo_id) |> deframe())

phyto_commu_named <- phyto_commu_named |>
  select(date, order(colnames(phyto_commu_named)))

# Zooplankton
zoo_commu <- make_community_table(zoo, "taxo_id")

zoo_species <- zoo |>
  group_by(taxo_id) |>
  summarize() |>
  left_join(best_taxo, by = join_by(taxo_id == id))

zoo_commu_named <- zoo_commu |>
  rename(!!!zoo_species |> select(unique_name, taxo_id) |> deframe())

zoo_commu_named <- zoo_commu_named |>
  select(date, sample_no, quality_flag, order(colnames(zoo_commu_named)))

# Shiny app
ui <- page_fluid(
  theme = bs_theme(preset = "flatly"),
  navset_card_underline(
    nav_panel(
      "Phytoplankton",
      checkboxGroupInput(
        "taxa_phyto",
        "What taxa do you want to see ?",
        width = "1800",
        inline = TRUE,
        colnames(phyto_commu_named |> select(-date))
      ),
      tags$style(
        "#taxa_phyto .shiny-options-group {
          display: grid;
          grid-template-rows: repeat(25, auto);
          grid-auto-flow: column;
          height: 480;
          font-size: 11px;
        }
        #taxa_phyto .checkbox-inline {
          margin: 0 !important;
        }"
      ),
      layout_columns(
        actionButton("deselect_all_phyto", label = "Deselect All"),
        checkboxInput("display_phyto_sum", "Display sum of abundances"),
        numericInput("phyto_y_max", "y max", NA, width = "50%")
      ),
      plotOutput("phyto_plot")
    ),
    nav_panel(
      "Zooplankton",
      checkboxGroupInput(
        "taxa_zoo",
        "What taxa do you want to see ?",
        width = "1800",
        inline = TRUE,
        colnames(zoo_commu_named |> select(-c(date, sample_no, quality_flag)))
      ),
      tags$style(
        "#taxa_zoo .shiny-options-group {
          display: grid;
          grid-template-rows: repeat(25, auto);
          grid-auto-flow: column;
          height: 410px;
          font-size: 11px;
        }
        #taxa_zoo .checkbox-inline {
          margin: 0 !important;
        }"
      ),
      layout_columns(
        actionButton("deselect_all_zoo", label = "Deselect All"),
        checkboxInput("display_zoo_sum", "Display sum of abundances"),
        checkboxInput("hide_non_borea", "Hide non-BOREA values"),
        checkboxInput("divide_non_borea", "Divide non-BOREA values by 10"),
        checkboxInput("hide_flag_S", "Hide bad quality flags"),
        numericInput("zoo_y_max", "y max", NA, width = "50%")
      ),
      plotOutput("zoo_plot")
    )
  ),
)

server <- function(input, output, session) {
  columns_phyto <- reactive(phyto_commu_named |> select(date, input$taxa_phyto))

  columns_zoo <- reactive({
    out <- zoo_commu_named

    if (input$divide_non_borea) {
      out <- out |>
        mutate_at(
          vars(-c(date, sample_no)),
          funs(ifelse(
            (substr(out$sample_no, 1, 5) == "BOREA"),
            .,
            . / 10
          ))
        )
    }
    
    if (input$hide_non_borea) {
      out <- out |>
        filter(substr(sample_no, 1, 5) == "BOREA")
    }

    if (input$hide_flag_S) {
      out <- out |>
        filter(quality_flag == "A")
    }

    out |> select(date, input$taxa_zoo)
  })

  phyto_sum <- reactive({
    if (input$display_phyto_sum) {
      geom_line(aes(y = sum**(1 / 4)))
    } else {
      geom_blank()
    }
  })

  output$phyto_plot <- renderPlot({
    columns_phyto() |>
      mutate(sum = rowSums(across(-date))) |>
      pivot_longer(-c(date, sum), names_to = "taxa", values_to = "val") |>
      # filter(val > 0) |>
      ggplot(aes(x = date)) +
      phyto_sum() +
      geom_point(aes(y = val**(1 / 4), color = taxa)) +
      scale_y_continuous(limits = c(0, input$phyto_y_max)) +
      labs(
        x = "Date",
        y = "Abundance^(1/4)",
        color = "Taxa --------------------------------------------------"
      ) +
      theme_timeseries(breaks = "1 year")
  })

  zoo_sum <- reactive({
    if (input$display_zoo_sum) {
      geom_line(aes(y = sum**(1 / 4)))
    } else {
      geom_blank()
    }
  })

  output$zoo_plot <- renderPlot({
    columns_zoo() |>
      mutate(sum = rowSums(across(-date))) |>
      pivot_longer(-c(date, sum), names_to = "taxa", values_to = "val") |>
      # filter(val > 0) |>
      ggplot(aes(x = date)) +
      zoo_sum() +
      geom_point(aes(y = val**(1 / 4), color = taxa)) +
      scale_y_continuous(limits = c(0, input$zoo_y_max)) +
      labs(
        x = "Date",
        y = "Abundance^(1/4)",
        color = "Taxa --------------------------------------------------"
      ) +
      theme_timeseries(breaks = "1 year")
  })

  observeEvent(
    eventExpr = input$deselect_all_phyto,
    handlerExpr = {
      updateCheckboxGroupInput(
        session = session,
        inputId = "taxa_phyto",
        selected = character(0)
      )
    }
  )

  observeEvent(
    eventExpr = input$deselect_all_zoo,
    handlerExpr = {
      updateCheckboxGroupInput(
        session = session,
        inputId = "taxa_zoo",
        selected = character(0)
      )
    }
  )
}

  shinyApp(ui, server)