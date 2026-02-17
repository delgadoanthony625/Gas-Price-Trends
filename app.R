library(shiny)
library(ggplot2)
library(dplyr)
library(readr)
library(rmarkdown)

gas <- read.csv("data/gas.csv") %>%
  mutate(date = as.Date(date))

source("R/needed_functions.R")

ui <- navbarPage(
  title = "Fuel Price Explorer",
  
  tabPanel(
    "Visualization",
    sidebarLayout(
      sidebarPanel(
        selectInput(
          "fuel",
          "Fuel Type:",
          choices = unique(gas$fuel),
          selected = "gasoline"
        ),
        
        uiOutput("grade_ui"),
        
        dateRangeInput(
          "dates",
          "Date Range:",
          start = min(gas$date),
          end = max(gas$date)
        )
      ),
      
      mainPanel(
        plotOutput("price_plot")
      )
    )
  ),
  
  tabPanel(
    "Summary Table",
    fluidPage(
      h3("Fuel Price Summary Statistics"),
      tableOutput("price_table")
    )
  ),
  
  tabPanel(
    "About",
    includeMarkdown("about.Rmd")
  )
)

server <- function(input, output) {
  
  output$grade_ui <- renderUI({
    available_grades <- gas %>%
      filter(fuel == input$fuel) %>%
      pull(grade) %>%
      unique()
    
    selectInput("grade", "Fuel Grade:", choices = available_grades)
  })
  
  filtered_data <- reactive({
    req(input$fuel, input$grade, input$dates)
    
    gas %>%
      filter(
        fuel == input$fuel,
        grade == input$grade,
        date >= input$dates[1],
        date <= input$dates[2]
      )
  })
  
  output$price_plot <- renderPlot({
    df <- filtered_data()
    
    ggplot(df, aes(x = price)) +
      geom_histogram(fill = "orange", color = "white", bins = 30) +
      labs(
        title = paste("Price Distribution -", input$fuel, input$grade),
        x = "Price (USD)",
        y = "Frequency"
      ) +
      theme_minimal()
  })
  
  output$price_table <- renderTable({
    df <- filtered_data()
    
    df %>%
      summarise(
        observations = n(),
        avg_price = avg_price(df),
        min_price = min(price, na.rm = TRUE),
        max_price = max(price, na.rm = TRUE),
        median_price = median(price, na.rm = TRUE),
        standard_deviation_price = sd(price, na.rm = TRUE)
      )
  })
}

shinyApp(ui = ui, server = server)