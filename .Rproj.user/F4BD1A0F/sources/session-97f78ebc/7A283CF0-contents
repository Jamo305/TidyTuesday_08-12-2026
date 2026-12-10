# Shiny app: Shelter lifesaving by state, 2025
#
# One-off step (run once in your analysis script, after map_data is created):
#   dir.create("data", showWarnings = FALSE)
#   readr::write_csv(map_data, "data/shelter_clean.csv")
# Deployed apps should read a saved file, not call tt_load() at startup.

library(shiny)
library(tidyverse)
library(usmap)
library(scales)

shelter <- read_csv("data/shelter_clean.csv", show_col_types = FALSE)

metric_choices <- c(
  "Additional pets to save (gap)"       = "gap",
  "Gap per 1,000 people"                = "gap_per_1000",
  "Save rate (%)"                       = "save_pct",
  "Share of US gap (%)"                 = "share_calc"
)

ui <- fluidPage(
  titlePanel("Shelter lifesaving by US state, 2025"),
  sidebarLayout(
    sidebarPanel(
      selectInput("metric", "Metric", choices = metric_choices),
      sliderInput("top_n", "Number of states in bar chart", min = 5, max = 25, value = 12),
      checkboxInput("nokill_only", "Show only no-kill states", value = FALSE),
      helpText("Source: Best Friends Animal Society 2025 rankings via TidyTuesday.",
               "Some gaps are upper bounds (reported as '<').")
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Map",    plotOutput("map", height = "480px")),
        tabPanel("Top states", plotOutput("bars", height = "480px")),
        tabPanel("Table",  tableOutput("tbl"))
      )
    )
  )
)

server <- function(input, output, session) {

  # Filtered data, shared by all outputs (reactive: updates when inputs change)
  dat <- reactive({
    d <- shelter
    if (input$nokill_only) d <- filter(d, no_kill_statewide)
    d
  })

  metric_label <- reactive(names(metric_choices)[metric_choices == input$metric])

  output$map <- renderPlot({
    plot_usmap(data = dat(), values = input$metric, regions = "states") +
      scale_fill_viridis_c(option = "magma", direction = -1,
                           name = metric_label(), na.value = "grey85",
                           labels = label_number(big.mark = ",")) +
      theme(legend.position = "right")
  })

  output$bars <- renderPlot({
    dat() %>%
      slice_max(.data[[input$metric]], n = input$top_n, with_ties = FALSE) %>%
      mutate(state = fct_reorder(state, .data[[input$metric]])) %>%
      ggplot(aes(x = .data[[input$metric]], y = state, fill = gap_is_upper_bound)) +
      geom_col() +
      scale_fill_manual(values = c(`FALSE` = "#2a6f97", `TRUE` = "#adb5bd"),
                        labels = c("Exact", "Upper bound"), name = NULL) +
      scale_x_continuous(labels = label_number(big.mark = ",")) +
      labs(x = metric_label(), y = NULL) +
      theme_minimal(base_size = 14)
  })

  output$tbl <- renderTable({
    dat() %>%
      select(State = state, Gap = gap, `Gap per 1,000` = gap_per_1000,
             `Save rate (%)` = save_pct, `No-kill` = no_kill_statewide) %>%
      arrange(desc(Gap))
  }, digits = 2)
}

shinyApp(ui, server)
