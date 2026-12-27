library(shiny)
library(tidyverse)

poy <- readRDS("poy.rds") |>
  mutate(decade = factor(floor(year / 10) * 10))

ui <- fluidPage(
  titlePanel("Time Person of the Year"),
  sidebarLayout(
    sidebarPanel(
      sliderInput("years", "Years", min(poy$year), max(poy$year),
                  range(poy$year), sep = ""),
      selectInput("gender", "Gender", c("All", sort(unique(na.omit(poy$gender))))),
      selectInput("occ", "Occupation", c("All", sort(unique(na.omit(poy$occupation)))))
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Table", tableOutput("tbl")),
        tabPanel("Categories", plotOutput("cat_plot")),
        tabPanel("Ages", plotOutput("age_plot")),
        tabPanel("Timeline", plotOutput("time_plot"))
      )
    )
  )
)

server <- function(input, output) {
  
  filtered <- reactive({
    d <- poy |> filter(between(year, input$years[1], input$years[2]))
    if (input$gender != "All") d <- filter(d, gender == input$gender)
    if (input$occ != "All") d <- filter(d, occupation == input$occ)
    validate(need(nrow(d) > 0, "No one matches these filters."))
    d
  })
  
  output$tbl <- renderTable({
    select(filtered(), year, name, gender, occupation, profession)
  })
  
  output$cat_plot <- renderPlot({
    filtered() |>
      count(decade, occupation) |>
      ggplot(aes(decade, n, fill = occupation)) +
      geom_col() +
      labs(x = "Decade", y = "Count", fill = NULL) +
      theme_minimal()
  })
  
  output$age_plot <- renderPlot({
    d <- filter(filtered(), !is.na(age_when_named))
    validate(need(nrow(d) > 0, "No ages available for this selection."))
    ggplot(d, aes(age_when_named)) +
      geom_histogram(binwidth = 5, boundary = 0,
                     fill = "steelblue", colour = "white") +
      labs(x = "Age when named", y = "Count") +
      theme_minimal()
  })
  
  output$time_plot <- renderPlot({
    ggplot(filtered(), aes(year, occupation, colour = gender)) +
      geom_point(size = 3, alpha = 0.7) +
      labs(x = "Year", y = NULL, colour = NULL) +
      theme_minimal()
  })
}

shinyApp(ui, server)