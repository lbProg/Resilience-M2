library(bslib)
library(cmocean)
library(dplyr)
library(ggplot2)
library(ggrepel)
library(here)
library(lubridate)
library(shiny)
library(tibble)
library(tidyr)
library(vegan)

sapply(list.files("Functions", full.names = TRUE), source)

# Data -------------------------------------------------------------------

gravelines_zoo <- read.csv("Data/gravelines_zoo.csv")

zoo_groups_traits <- read.csv("Data/zoo_groups_lifecycle.csv") |>
  mutate(taxo_id = as.character(taxo_id))

gravelines_zoo <- clean_gravelines_data(gravelines_zoo)|>
  left_join(zoo_groups_traits) |>
  filter(superior_group != "REMOVE") |>
  group_by(date) |>
  filter(!(all(superior_group == "Fish_larva"))) |>
  ungroup()

# App --------------------------------------------------------------------

ui <- page_fluid(
  theme = bs_theme(preset = "flatly"),
  mainPanel(
    width = 12,
    column(
      width = 12,
      checkboxGroupInput(
        "zoo_groups",
        "Zooplankton groups",
        width = "1000",
        inline = TRUE,
        choiceNames = sort(unique(paste(
          substr(gravelines_zoo$lifecycle, 1, 1),
          gravelines_zoo$superior_group
        ))),
        choiceValues = unique(gravelines_zoo$superior_group)[order(unique(paste(
          substr(gravelines_zoo$lifecycle, 1, 1),
          gravelines_zoo$superior_group
        )))]
      ),
      actionButton("deselect_all_zoo", label = "Deselect All"),
      actionButton("select_holo", label = "Select all holoplankton"),
      actionButton("select_mero", label = "Select all meroplankton"),
    ),
    column(
      width = 8,
      fluidRow(
        selectInput(
          "axis_1",
          "x axis",
          choices = paste0("PC", seq(1:10)),
          selected = "PC1"
        ),
        selectInput(
          "axis_2",
          "y axis",
          choices = paste0("PC", seq(1:10)),
          selected = "PC1"
        )
      ),
      actionButton("compute_pca", "Compute PCA"),
      plotOutput("zoo_pca", width = "600px", height = "600px"),
    )
  ),
  tags$style(
    "#zoo_groups .shiny-options-group {
      display: grid;
      grid-template-rows: repeat(5, auto);
      grid-auto-flow: column;
      height: 480;
      font-size: 11px;
    }"
  )
)

server <- function(input, output, session) {

  # PCA computation

  filtered_zoo_commu <- eventReactive(input$compute_pca, ignoreNULL = TRUE, {
    gravelines_zoo |>
      filter(superior_group %in% input$zoo_groups) |>
      make_community_table("superior_group")
  })

  stl_commu <- eventReactive(input$compute_pca, ignoreNULL = TRUE, {
    all_dates <- data.frame(
      date = seq(as.Date("1998-01-01"), as.Date("2024-12-01"), "1 month")
    )
    
    zoo_commu_monthly <- filtered_zoo_commu() |>
      group_by(date = floor_date(date, "month")) |>
      summarize(across(everything(), mean)) |>
      mutate(across(-date, ~ .**(1 / 4))) |>
      right_join(all_dates) |>
      arrange(date)

    zoo_commu_monthly[is.na(zoo_commu_monthly)] <- 0

    zoo_commu_monthly |>
      mutate(across(
        everything(),
        ~ (
          # stl(ts(., frequency = 12, start = c(1998, 1)), "per")$time.series[, 1] +
          stl(ts(., frequency = 12, start = c(1998, 1)), "per")$time.series[, 2] +
          stl(ts(., frequency = 12, start = c(1998, 1)), "per")$time.series[, 3]
        )
      )) |>
      mutate(across(everything(), ~ . + 10)) |>
      mutate(date = zoo_commu_monthly$date, .before = everything())
  })

  zoo_pca <- eventReactive(input$compute_pca, ignoreNULL = TRUE, {
    stl_commu() |>
      select(-date) |>
      decostand("hellinger") |>
      rda() |>
      extract_pca_data(scaling = 1)
  })

  grouping <- eventReactive(input$compute_pca, ignoreNULL = TRUE, {
    year(stl_commu()$date)
  })

  axis_1 <- eventReactive(input$compute_pca, ignoreNULL = TRUE, {
    input$axis_1
  })

  axis_2 <- eventReactive(input$compute_pca, ignoreNULL = TRUE, {
    input$axis_2
  })

  observeEvent(input$compute_pca, ignoreNULL = TRUE, {
    output$zoo_pca <- renderPlot(
      plot_pca(
        zoo_pca(),
        "Year",
        grouping(),
        ax_1 = axis_1(),
        ax_2 = axis_2()
      ) +
        scale_color_viridis_d()
    )
  })

  # Selection buttons

  observeEvent(
    eventExpr = input$deselect_all_zoo,
    handlerExpr = {
      updateCheckboxGroupInput(
        session = session,
        inputId = "zoo_groups",
        selected = character(0)
      )
    }
  )

  observeEvent(
    eventExpr = input$select_holo,
    handlerExpr = {
      updateCheckboxGroupInput(
        session = session,
        inputId = "zoo_groups",
        selected = unique(gravelines_zoo$superior_group)[order(unique(paste(
          substr(gravelines_zoo$lifecycle, 1, 1),
          gravelines_zoo$superior_group
        )))][1:29]
      )
    }
  )

  observeEvent(
    eventExpr = input$select_mero,
    handlerExpr = {
      updateCheckboxGroupInput(
        session = session,
        inputId = "zoo_groups",
        selected = unique(gravelines_zoo$superior_group)[order(unique(paste(
          substr(gravelines_zoo$lifecycle, 1, 1),
          gravelines_zoo$superior_group
        )))][30:40]
      )
    }
  )
}

shinyApp(ui, server)