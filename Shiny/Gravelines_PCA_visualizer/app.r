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

zoo_commu <- make_community_table(gravelines_zoo, "superior_group")
zoo_contrib <- compute_taxa_contribution(zoo_commu)

gravelines_zoo <- gravelines_zoo |>
  left_join(zoo_contrib, by = join_by(superior_group == taxo_id)) |>
  filter(percent_zero < 95) |>
  filter(superior_group != "Cyclopinoides")

# App --------------------------------------------------------------------

zoo_groups_input <- checkboxGroupInput(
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
)

ui <- page_fluid(
  theme = bs_theme(preset = "flatly"),
  navset_card_underline(
    nav_panel(
      "PCA visualization",
      card(
        column(
          width = 12,
          zoo_groups_input,
          actionButton("deselect_all_zoo", label = "Deselect All"),
          actionButton("select_holo", label = "Select all holoplankton"),
          actionButton("select_mero", label = "Select all meroplankton"),
          actionButton("select_copepods", label = "Select all copepods"),
        )
      ),
      card(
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
            selected = "PC2"
          )
        ),
        actionButton("compute_pca", "Compute PCA"),

        fluidRow(
          plotOutput("zoo_pca", width = "700px", height = "700px"),
          plotOutput("pca_axes", width = "1000px", height = "700px")
        ),
        
        col_widths = c(1, 1),
        row_heights = c(1, 2)
      )
    ),
    nav_panel(
      "Time-constrained clustering"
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

  deseasonalized_commu <- eventReactive(input$compute_pca, ignoreNULL = TRUE, {
    all_dates <- data.frame(
      date = seq(as.Date("1998-01-01"), as.Date("2024-12-01"), "1 month")
    )
    
    zoo_commu_monthly <- filtered_zoo_commu() |>
      group_by(date = floor_date(date, "month")) |>
      summarize(across(everything(), mean)) |>
      right_join(all_dates) |>
      arrange(date)

    zoo_commu_monthly[is.na(zoo_commu_monthly)] <- 0

    zoo_commu_monthly |>
      mutate(date = zoo_commu_monthly$date, .before = everything()) |>
      filter(!if_all(-1, ~ . == 0))
  })

  zoo_pca <- eventReactive(input$compute_pca, ignoreNULL = TRUE, {
    deseasonalized_commu() |>
      select(-date) |>
      decostand("hellinger") |>
      rda() |>
      extract_pca_data(scaling = 1)
  })

  grouping <- eventReactive(input$compute_pca, ignoreNULL = TRUE, {
    year(deseasonalized_commu()$date)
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

    output$pca_axes <- renderPlot(
      plot_pca_axes(zoo_pca(), deseasonalized_commu(), 6)
    )
  })

  # Selection buttons

  zoo_buttons_names <- unique(gravelines_zoo$superior_group)[
    order(
      unique(
        paste(
          substr(gravelines_zoo$lifecycle, 1, 1),
          gravelines_zoo$superior_group
        )
      )
    )
  ]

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
        selected = zoo_buttons_names[1:21]
      )
    }
  )

  observeEvent(
    eventExpr = input$select_mero,
    handlerExpr = {
      updateCheckboxGroupInput(
        session = session,
        inputId = "zoo_groups",
        selected = zoo_buttons_names[22:34]
      )
    }
  )

  observeEvent(
    eventExpr = input$select_copepods,
    handlerExpr = {
      updateCheckboxGroupInput(
        session = session,
        inputId = "zoo_groups",
        selected = unique(gravelines_zoo$superior_group[which(
          gravelines_zoo$copepod == "cop"
        )])
      )
    }
  )
}

shinyApp(ui, server)